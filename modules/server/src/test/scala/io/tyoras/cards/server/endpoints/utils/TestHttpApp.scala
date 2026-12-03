package io.tyoras.cards.server.endpoints.utils

import cats.data.{Kleisli, OptionT}
import cats.effect.IO
import io.github.iltotore.iron.*
import io.tyoras.cards.domain.auth.config.AuthConfig
import io.tyoras.cards.domain.auth.model.TokenExpiration
import io.tyoras.cards.domain.auth.{JWTGenerator, JwtExpiration}
import io.tyoras.cards.domain.user.model.User
import io.tyoras.cards.server.Server
import io.tyoras.cards.server.config.HttpConfig
import io.tyoras.cards.server.endpoints.Endpoint
import io.tyoras.cards.server.endpoints.auth.AuthEndpoint
import org.http4s.headers.Authorization
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.{AuthScheme, Credentials, HttpRoutes, Request}

import scala.concurrent.duration.DurationInt

object TestHttpApp:
  val authConfig: AuthConfig = AuthConfig("test-secret-key", TokenExpiration(1.hour))
  val httpConfig: HttpConfig = HttpConfig("localhost", 0, 0, Set.empty)

  /** The real server [[Server.HttpWsApp]] exposing the endpoint (and the auth endpoint). Requests without an `Authorization` header get a valid JWT
    * authenticating them as the given user.
    */
  def of(endpoint: Endpoint[IO], authenticatedAs: User.Existing): IO[HttpRoutes[IO]] =
    of(endpoint, authenticatedAs, new TestAuthService(authenticatedAs))

  /** Same as above with a given auth service, to check the calls it received */
  def of(endpoint: Endpoint[IO], authenticatedAs: User.Existing, authService: TestAuthService): IO[HttpRoutes[IO]] =
    for
      authEndpoint <- AuthEndpoint.of[IO](authService)
      wsBuilder    <- WebSocketBuilder2[IO]
      token        <- JwtExpiration.make[IO].flatMap(JWTGenerator.make(_, authConfig).create(authenticatedAs))
      app    = Server.HttpWsApp.of(httpConfig, authConfig, authService)(authEndpoint, endpoint)(wsBuilder)
      bearer = Authorization(Credentials.Token(AuthScheme.Bearer, token.value))
    yield Kleisli { (req: Request[IO]) =>
      val authenticated = if req.headers.contains[Authorization] then req else req.putHeaders(bearer)
      OptionT.liftF(app.run(authenticated))
    }
