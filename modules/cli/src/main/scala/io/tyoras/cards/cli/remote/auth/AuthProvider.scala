package io.tyoras.cards.cli.remote.auth

import cats.effect.std.AtomicCell
import cats.effect.{Async, Sync}
import dev.profunktor.auth.jwt.JwtToken
import io.tyoras.cards.cli.remote.client.AuthClient
import io.tyoras.cards.cli.remote.config.AuthConfig
import cats.syntax.all.*
import io.tyoras.cards.cli.remote.auth.AuthError.UserNotAuthenticated
import io.tyoras.cards.domain.user.model.User
import org.typelevel.log4cats.LoggerFactory

import scala.util.control.NoStackTrace

final case class AuthCredentials(userId: User.ID, token: JwtToken)
enum AuthError(detail: String) extends Exception(s"Auth error: $detail") with NoStackTrace:
  case LoginFailure(detail: String) extends AuthError("")
  case UserNotAuthenticated         extends AuthError("User is not authenticated")

trait AuthProvider[F[_]]:
  def connectedUserCredentials: F[AuthCredentials]
  def reconnect: F[Unit]

object AuthProvider:
  def make[F[_] : Async : LoggerFactory](config: AuthConfig, authClient: AuthClient[F]): F[AuthProvider[F]] =
    val logger                                   = LoggerFactory.getLogger
    val attemptLogin: F[Option[AuthCredentials]] =
      authClient
        .login(config.userName, config.password)
        .flatTap(c => logger.info(s"User ${config.userName}[id = ${c.userId}] authenticated successfully"))
        .map(_.some)
        .handleErrorWith(logger.error(_)(s"Login attempt failed").as(None))

    def logout(credentials: AuthCredentials): F[Unit] =
      authClient.logout(credentials).void

    for
      authRef      <- AtomicCell[F].of[Option[AuthCredentials]](None)
      loginAttempt <- attemptLogin
      _            <- authRef.set(loginAttempt)
    yield new:
      override def connectedUserCredentials: F[AuthCredentials] =
        authRef.get.flatMap(Sync[F].fromOption(_, UserNotAuthenticated))

      override def reconnect: F[Unit] =
        authRef.evalUpdate(
          _.fold(none.pure)(
            logout(_)
              *> attemptLogin
          )
        )
