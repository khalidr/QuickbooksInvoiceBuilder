package com.jcube.quickbooks.services

import cats.effect.Async
import cats.effect.kernel.Resource
import cats.implicits.catsSyntaxOptionId
import cats.syntax.applicative._
import cats.syntax.applicativeError._
import cats.syntax.either._
import cats.syntax.flatMap._
import com.jcube.quickbooks.model.online.IntuitErrorResponse
import com.jcube.quickbooks.model.{Config, IntuitResponseError, RestClientError}
import io.circe.jawn.decode
import io.circe.syntax._
import io.circe.{Decoder, Encoder}
import sttp.client3.asynchttpclient.cats.AsyncHttpClientCatsBackend
import sttp.client3.circe.{asJson, circeBodySerializer}
import sttp.client3.{HttpError, SttpBackend, basicRequest}
import sttp.model.{HeaderNames, MediaType, Uri}

abstract class RestService[F[_] : Async] {
  protected def config: Config

  //implicit val logger: Logger[F] = Slf4jLogger.getLogger[F]

  protected lazy val backend: Resource[F, SttpBackend[F, Any]] = AsyncHttpClientCatsBackend.resource[F]()

  private lazy val baseRequest = basicRequest
    .contentType(MediaType.ApplicationJson)
    .header(HeaderNames.Authorization, config.authorization.value)
    .cookie("provisional_ivid", config.cookie.value.trim)
    .header(HeaderNames.Accept, MediaType.ApplicationJson.toString())

  protected def get[Rs: Decoder](url: Uri): F[Rs] =
    backend.use { backend =>
      baseRequest
        .get(url)
        .response(asJson[Rs])
        .send(backend).flatMap { response =>
          response.code match {
            case code if code.isSuccess =>
              response.body match {
                case Right(data) => data.pure
                case Left(err) =>
                  RestClientError(err.getMessage).raiseError
              }
            case _ =>
              response.body match {
                case Right(data) => RestClientError(data.toString).raiseError
                case Left(HttpError(body, statusCode)) =>

                  response.contentType match {
                    case Some(content) if content == MediaType.ApplicationJson.toString() =>
                      import io.circe.generic.auto._
                      decode[IntuitErrorResponse](body)
                        .fold(err => RestClientError(s"Response could not be serialized to IntuitErrorResponse for Get $url: ${err.getMessage}").raiseError,
                          iResp => IntuitResponseError(url, statusCode, iResp.Fault.Error, time = iResp.time, None).raiseError)

                    case _ => IntuitResponseError(url, statusCode, body, None, None).raiseError
                  }
              }
          }
        }
    }

  protected def post[Rq: Encoder](body: Rq, url: Uri): F[Unit] =
    backend
      .use { backend =>
        baseRequest
          .post(url)
          .body(body.asJson)
          .send(backend)
          .flatMap { response =>
            response.code match {
              case code if code.isSuccess =>
                ().pure

              case _ =>
                response.body match {
                  case Right(data) => RestClientError(data).raiseError
                  case Left(errorStr) =>

                    response.contentType match {
                      case Some(content) if content == MediaType.ApplicationJson.toString() =>
                        import io.circe.generic.auto._
                        decode[IntuitErrorResponse](errorStr)
                          .fold(err => RestClientError(s"Response could not be serialized to IntuitErrorResponse for Get $url: ${err.getMessage}").raiseError,
                            iResp => IntuitResponseError(url, response.code, iResp.Fault.Error, time = iResp.time, None).raiseError)

                      case _ => IntuitResponseError(url, response.code, errorStr, None, body.asJson.spaces2.some).raiseError
                    }
                }
            }
          }
      }

}
