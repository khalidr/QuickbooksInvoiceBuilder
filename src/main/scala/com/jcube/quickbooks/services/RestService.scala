package com.jcube.quickbooks.services

import cats.effect.Async
import cats.effect.kernel.Resource
import cats.syntax.applicative._
import cats.syntax.applicativeError._
import cats.syntax.flatMap._
import com.jcube.quickbooks.model.{Config, RestClientError}
import io.circe.syntax._
import io.circe.{Decoder, Encoder}
import sttp.client3.asynchttpclient.cats.AsyncHttpClientCatsBackend
import sttp.client3.circe.{asJson, circeBodySerializer}
import sttp.client3.{SttpBackend, basicRequest}
import sttp.model.{HeaderNames, MediaType, StatusCode, Uri}

sealed abstract class BaseRestService[F[_] : Async] {
  protected def config: Config

  protected lazy val backend: Resource[F, SttpBackend[F, Any]] = AsyncHttpClientCatsBackend.resource[F]()

  private lazy val baseRequest = basicRequest
    .contentType(MediaType.ApplicationJson)
    .header(HeaderNames.Authorization, config.authorization.value)
    .cookie("provisional_ivid", config.cookie.value.trim)
    .header(HeaderNames.Accept, MediaType.ApplicationJson.toString())

  protected [BaseRestService] def get[Rs: Decoder](url: Uri): F[Rs] =
    backend.use { backend =>
      baseRequest
        .get(url)
        .response(asJson[Rs])
        .send(backend).flatMap { response =>
        println(response)
          response.code match {
            case code if code.isSuccess =>
              response.body match {
                case Right(data) => data.pure
                case Left(err) =>
                  RestClientError(err.getMessage).raiseError
              }
            case failureCode =>
              response.body match {
                case Right(data) => RestClientError(data.toString).raiseError
                case Left(err) =>
                  RestClientError(err.getMessage).raiseError
              }
          }
        } /*.adaptErr {
        case err =>

          RestClientError(err.getMessage)
      }*/

    }

  protected [BaseRestService] def post[Rq: Encoder, Rs: Decoder](body: Rq, url: Uri): F[Unit] =
    backend.use { backend =>
      baseRequest
        .post(url)
        .body(body.asJson)
        .response(asJson[Rs])
        .send(backend).flatMap { response =>
          response.code match {
            case code if code.isSuccess =>
              response.body match {
                case Right(data) => ().pure
                case Left(err) => RestClientError(err.getMessage).raiseError
              }
            case failureCode =>
              response.body match {
                case Right(data) => RestClientError(data.toString).raiseError
                case Left(err) => RestClientError(err.getMessage).raiseError
              }
          }
        }
    }

}

abstract class RestService[F[_]: Async, A:  Decoder, Id] extends BaseRestService[F]{
  def baseUrl: Uri
  def get(id:Id): F[A] = super.get(baseUrl.addPath(id.toString))
}
