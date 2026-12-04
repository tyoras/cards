package io.tyoras.cards.cli.remote.client

import cats.effect.Async
import io.tyoras.cards.cli.remote.config.CardsClientConfig
import org.http4s.{AuthScheme, Credentials, Headers, Method, Request}
import org.http4s.client.Client
import org.http4s.circe.*
import org.http4s.circe.CirceEntityCodec.circeEntityDecoder
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import io.tyoras.cards.domain.auth.model.Password
import io.tyoras.cards.shared.endpoint.auth.Payloads
import io.tyoras.cards.shared.endpoint.auth.Payloads.Response.SuccessfulLogin
import cats.syntax.all.*
import io.tyoras.cards.cli.remote.auth.AuthCredentials
import io.tyoras.cards.domain.user.model.User
import org.http4s.client.middleware.RetryPolicy.exponentialBackoff
import org.http4s.client.middleware.{Logger, Retry, RetryPolicy}
import org.http4s.headers.Authorization

import scala.concurrent.duration.DurationInt

trait AuthClient[F[_]]:
  def login(userName: User.Name, password: Password): F[AuthCredentials]
  def logout(credentials: AuthCredentials): F[Boolean]

object AuthClient:
  def make[F[_] : Async](config: CardsClientConfig, httpClient: Client[F]): AuthClient[F] = {
    val retryPolicy = RetryPolicy[F](backoff = exponentialBackoff(3.second, maxRetry = 5))
    val retryClient = Logger.colored[F](logHeaders = true, logBody = false)(Retry(retryPolicy)(httpClient))
    new AuthClient[F]:
      override def login(userName: User.Name, password: Password): F[AuthCredentials] =
        val loginRequest = Request[F](
          method = Method.POST,
          uri = config.apiUri / "auth" / "login"
        ).withEntity(
          Payloads.Request.Login(Some(userName), Some(password))
        )
        retryClient.expect[SuccessfulLogin](loginRequest).map(r => AuthCredentials(r.userId, r.token))

      override def logout(credentials: AuthCredentials): F[Boolean] =
        val logoutRequest = Request[F](Method.DELETE, config.apiUri / "auth" / "logout").putHeaders(
          Headers(
            Authorization(Credentials.Token(AuthScheme.Bearer, credentials.token.value))
          )
        )
        retryClient.successful(logoutRequest)
  }
