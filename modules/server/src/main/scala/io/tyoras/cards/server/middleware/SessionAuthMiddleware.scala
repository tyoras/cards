package io.tyoras.cards.server.middleware

import cats.MonadThrow
import cats.data.{Kleisli, OptionT}
import cats.syntax.all.*
import dev.profunktor.auth.AuthHeaders
import dev.profunktor.auth.jwt.*
import io.tyoras.cards.domain.auth.AuthService
import io.tyoras.cards.domain.auth.config.AuthConfig
import io.tyoras.cards.domain.auth.model.AuthError
import io.tyoras.cards.domain.user.model.User
import org.http4s.dsl.Http4sDsl
import org.http4s.headers.`WWW-Authenticate`
import org.http4s.server.AuthMiddleware
import org.http4s.{AuthedRoutes, Challenge, Request}
import pdi.jwt.exceptions.JwtException

/** Same flow as [[dev.profunktor.auth.JwtAuthMiddleware]], which answers 403 to every failure, except that a token without an active session (revoked or never
  * issued) gets a 401 so clients know they have to log in again.
  */
object SessionAuthMiddleware:
  enum AuthFailure:
    case MissingToken, InvalidToken, UnknownSession, UnknownUser

  def apply[F[_] : MonadThrow](authConfig: AuthConfig, authService: AuthService[F]): AuthMiddleware[F, User.Existing] =
    val dsl = new Http4sDsl[F] {}
    import dsl.*

    val jwtAuth = JwtAuth.hmac(authConfig.secretKey.toCharArray, authConfig.hmacAlgo)

    val onFailure: AuthedRoutes[AuthFailure, F] = Kleisli { req =>
      req.context match
        case AuthFailure.UnknownSession => OptionT.liftF(Unauthorized(`WWW-Authenticate`(Challenge("Bearer", "cards"))))
        case _                          => OptionT.liftF(Forbidden())
    }

    val authUser: Kleisli[F, Request[F], Either[AuthFailure, User.Existing]] = Kleisli { request =>
      AuthHeaders.getBearerToken(request).fold(AuthFailure.MissingToken.asLeft[User.Existing].pure[F]) { token =>
        jwtDecode[F](token, jwtAuth).flatMap(authService.authenticator(token)).map(_.toRight(AuthFailure.UnknownUser)).recover {
          case _: JwtException          => AuthFailure.InvalidToken.asLeft
          case AuthError.UnknownSession => AuthFailure.UnknownSession.asLeft
        }
      }
    }

    AuthMiddleware(authUser, onFailure)
