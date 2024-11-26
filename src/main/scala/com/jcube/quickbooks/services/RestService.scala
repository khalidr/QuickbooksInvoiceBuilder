package com.jcube.quickbooks.services

import cats.effect.Async
import cats.effect.kernel.Resource
import cats.implicits.{catsSyntaxOptionId, catsSyntaxSemigroup, toTraverseOps}
import cats.syntax.applicative._
import cats.syntax.applicativeError._
import cats.syntax.either._
import cats.syntax.flatMap._
import com.jcube.quickbooks.model.{Config, IntuitResponseError, RestClientError}
import io.circe
import io.circe.jawn.decode
import io.circe.syntax._
import io.circe.{Decoder, Encoder, Json}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import retry.RetryPolicies.limitRetries
import retry._
import sttp.client3.asynchttpclient.cats.AsyncHttpClientCatsBackend
import sttp.client3.circe.{asJson, circeBodySerializer}
import sttp.client3.{DeserializationException, HttpError, Response, ResponseException, SttpBackend, SttpClientException, basicRequest}
import sttp.model.{HeaderNames, MediaType, StatusCode, Uri}

import java.net.ConnectException
import scala.concurrent.duration.DurationInt


abstract class RestService[F[_] : Async] {
  protected def config: Config

  private def retryPolicy: RetryPolicy[F] = limitRetries(10) |+| RetryPolicies.exponentialBackoff(500.millis)

  private def tooManyConnectionsRetryPolicy: RetryPolicy[F] = RetryPolicies.constantDelay(1.minute)

  private implicit val logger: Logger[F] = Slf4jLogger.getLogger[F]

  protected lazy val backend: Resource[F, SttpBackend[F, Any]] = AsyncHttpClientCatsBackend.resource[F]()

  private lazy val baseRequest = basicRequest
    .contentType(MediaType.ApplicationJson)
    .header(HeaderNames.Authorization, config.authorization.value)
    .cookie("provisional_ivid", config.cookie.value.trim)
    .header(HeaderNames.Accept, MediaType.ApplicationJson.toString())
  //.header("intuit-company-id", "0000000000")

  private def isWorthRetrying(error: Throwable): F[Boolean] = error match {
    //Unexpected critical error. (-20995)
    case i: IntuitResponseError if i.status.isServerError || (i.status.isClientError && i.errors.contains("Unexpected critical error. (-20995)")) => true.pure
    case _: SttpClientException => true.pure
    case _: ConnectException => true.pure
    case _ => false.pure
  }

  private def shouldRetryTooManyConnections(error: Throwable): F[Boolean] =
    error match {
      case i: IntuitResponseError if i.status == StatusCode.TooManyRequests => true.pure
      case _ => false.pure
    }

  private def onRetryError(error: Throwable, details: RetryDetails) = {
    logger.warn(error)(s"Error encountered on attempt ${details.retriesSoFar + 1}: ${error.getMessage}")
  }

  private def retryTooManyConnections[Rs](action: => F[Rs]) =
    retryingOnSomeErrors(
      policy = tooManyConnectionsRetryPolicy,
      isWorthRetrying = shouldRetryTooManyConnections,
      onError = onRetryError
    )(action)

  private def retry[Rs](action: => F[Rs]) =
    retryingOnSomeErrors(
      policy = retryPolicy,
      isWorthRetrying = isWorthRetrying,
      onError = onRetryError
    )(retryTooManyConnections(action))

  protected def get[Rs: Decoder](url: Uri): F[Rs] =
    retry {
      backend.use { backend =>
        baseRequest
          .get(url)
          .response(asJson[Json])
          .send(backend)
          .flatMap { response =>
            response.code match {
              case code if code.isSuccess =>
                response.body match {
                  case Right(data) => logger.debug(s"Response from $url: ${data.noSpaces}") >> data.as[Rs].liftTo
                  case Left(err) =>
                    RestClientError(url, err.getMessage, err.some, response.code).raiseError
                }
              case _ =>
                handleErrorResponse(url, response, None)
            }
          }
      }
    }

  private def handleErrorResponse[Rs](url: Uri, response: Response[Either[ResponseException[String, circe.Error], Json]], request: Option[Json]): F[Rs] = {
    response.body match {
      case Right(data) => RestClientError(url, data.toString, None, response.code).raiseError
      case Left(d@DeserializationException(body, error)) => RestClientError(url, s"${error.getMessage}: $body", d.some, response.code).raiseError
      case Left(h@HttpError(responseBody, statusCode)) =>
        if (responseBody.isBlank)
          IntuitResponseError(url, statusCode, List.empty, None, None, h.some, responseBody.some).raiseError
        else
          response.contentType match {
            case Some(content) if content == MediaType.ApplicationJson.toString() =>
              decode[Json](responseBody)
                .fold(err => {
                  RestClientError(url,
                    s"Response could not be deserialized to IntuitErrorResponse for Get $url: ${err.getMessage}." +
                      s" ${request.map(j => s"Request: ${j.noSpaces}").getOrElse("")}. Response: ${responseBody}", err.some,
                    response.code
                  ).raiseError
                },
                  iResp => {
                    val errorMessagesOrError = ((iResp \\ "Detail") ++ (iResp \\ "detail") ++ (iResp \\ "Message") ++ (iResp \\ "message")).traverse {
                      _.as[Option[String]]
                    }

                    errorMessagesOrError match {
                      case Left(e) => IntuitResponseError(url, statusCode, e.getMessage(), time = None, request.map(_.noSpaces), e.some, responseBody.some).raiseError
                      case Right(v) =>
                        IntuitResponseError(url, statusCode, v.flatten.toString(), time = None, request.map(_.noSpaces), None, responseBody.some).raiseError
                    }
                  })
            case _ => IntuitResponseError(url, statusCode, responseBody, None, request.map(_.noSpaces), None, responseBody.some).raiseError
          }
    }
  }

  protected def post[Rq, Rs](body: Rq, url: Uri)(implicit rq: Encoder[Rq], rs: Decoder[Rs]): F[Rs] =
    retry {
      backend
        .use { backend =>
          val requestBody = body.asJson
          logger.debug(s"Request to $url: ${requestBody.noSpaces}") >>
            baseRequest
              .post(url)
              .body(requestBody)
              .response(asJson[Json])
              .send(backend)
              .flatMap { response =>
                response.code match {
                  case code if code.isSuccess =>
                    response.body.fold(err => RestClientError(url, err.getMessage, err.some, response.code).raiseError, { json =>
                      logger.debug(s"Response from $url: ${json.noSpaces}") >> json.as[Rs].liftTo
                    })
                  case _ => handleErrorResponse(url, response, requestBody.some)
                }
              }
        }
    }

  protected def post[Rq](body: Rq, url: Uri)(implicit rq: Encoder[Rq]): F[Unit] =
    retry {
      backend
        .use { backend =>
          val requestBody = body.asJson
          logger.debug(s"Request to $url: ${requestBody.noSpaces}") >>
            baseRequest
              .post(url)
              .body(requestBody)
              .send(backend)
              .flatMap { response =>
                response.code match {
                  case code if code.isSuccess =>
                    response.body.fold(err => RestClientError(url, err, None, code).raiseError, { jsonString =>
                      logger.debug(s"Response from $url: $jsonString") >> ().pure
                    })
                  case _ =>
                    response.body match {
                      case Left(error) => IntuitResponseError(url, response.code, error, None, body.asJson.toString().some, None, None).raiseError
                      case Right(_) => ().pure
                    }
                }
              }
        }
    }
}
