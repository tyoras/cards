package io.tyoras.cards.server.endpoints.auth

import cats.effect.*
import cats.syntax.all.*
import dev.profunktor.auth.jwt.JwtToken
import io.tyoras.cards.domain.auth.AuthService
import io.tyoras.cards.domain.user.model.User
import io.tyoras.cards.server.endpoints.Endpoint
import io.tyoras.cards.shared.endpoint.auth.Payloads
import io.tyoras.cards.shared.endpoint.auth.Payloads.Request
import io.tyoras.cards.shared.endpoint.auth.Payloads.Request.Login.given
import org.http4s.{AuthScheme, AuthedRoutes, Credentials, HttpRoutes, Response}
import org.http4s.dsl.Http4sDsl
import org.http4s.server.Router
import org.http4s.circe.*
import io.tyoras.cards.util.validation.syntax.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.headers.Authorization

object AuthEndpoint:
  def of[F[_] : Async](authService: AuthService[F]): F[Endpoint[F]] = Sync[F].delay {
    new Endpoint[F] with Http4sDsl[F] {

      override val routes: HttpRoutes[F] = Router {
        "login" -> HttpRoutes.of { case r @ POST -> Root =>
          r.as[Request.Login].flatMap(login)
        }
      }

      override val authedRoutes: AuthedRoutes[User.Existing, F] = AuthedRoutes.of { case r @ DELETE -> Root / "logout" as u =>
        logout(r.req, u)
      }

      private def login(loginRequest: Request.Login): F[Response[F]] =
        for
          attempt  <- loginRequest.validateF
          response <- authService
            .login(attempt)
            .flatMap(result => Ok(Payloads.Response.SuccessfulLogin(result.token, result.user.id)))
            .handleErrorWith(_ => Forbidden())
        yield response

      private def logout(request: org.http4s.Request[F], user: User.Existing): F[Response[F]] =
        val jwt =
          request.headers
            .get[Authorization]
            .collect { case Authorization(Credentials.Token(AuthScheme.Bearer, t)) =>
              JwtToken(t)
            }
            .get

        authService.logout(jwt, user.id) >> NoContent()
    }
  }
