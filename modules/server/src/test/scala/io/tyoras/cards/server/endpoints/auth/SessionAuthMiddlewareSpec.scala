package io.tyoras.cards.server.endpoints.auth

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import dev.profunktor.auth.jwt.*
import io.github.iltotore.iron.*
import io.tyoras.cards.domain.auth.AuthService
import io.tyoras.cards.domain.auth.config.AuthConfig
import io.tyoras.cards.domain.auth.model.{AuthError, LoginAttempt, LoginSuccess, TokenExpiration}
import io.tyoras.cards.domain.user.model.User
import io.tyoras.cards.server.endpoints.utils.TestData
import io.tyoras.cards.server.middleware.SessionAuthMiddleware
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.headers.{Authorization, `WWW-Authenticate`}
import org.http4s.implicits.*
import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import pdi.jwt.{JwtAlgorithm, JwtClaim}

import scala.concurrent.duration.*

class SessionAuthMiddlewareSpec extends AnyFunSpec with Matchers:
  private val secret     = "test-secret-key-that-is-at-least-32-bytes-long"
  private val authConfig = AuthConfig(secret.refineUnsafe, TokenExpiration.assume(5.minutes))

  private val activeToken  = jwtEncode[IO](JwtClaim("active"), JwtSecretKey(secret.getBytes), JwtAlgorithm.HS256).unsafeRunSync()
  private val revokedToken = jwtEncode[IO](JwtClaim("revoked"), JwtSecretKey(secret.getBytes), JwtAlgorithm.HS256).unsafeRunSync()
  private val unknownToken = jwtEncode[IO](JwtClaim("unknown"), JwtSecretKey(secret.getBytes), JwtAlgorithm.HS256).unsafeRunSync()
  private val forgedToken  =
    jwtEncode[IO](JwtClaim("active"), JwtSecretKey("another-secret-key-that-is-32-bytes-long".getBytes), JwtAlgorithm.HS256).unsafeRunSync()

  /** Resolves the user only for the active token, raises UnknownSession for the revoked one and finds no user for the others */
  private val authService = new AuthService[IO]:
    override def login(attempt: LoginAttempt): IO[LoginSuccess]                      = IO.raiseError(new UnsupportedOperationException("login"))
    override def logout(jwt: JwtToken, userId: User.ID): IO[Unit]                    = IO.raiseError(new UnsupportedOperationException("logout"))
    override def authenticate(jwt: JwtToken): IO[User.Existing]                      = IO.raiseError(new UnsupportedOperationException("authenticate"))
    override def purgeExpiredSessions: IO[Unit]                                      = IO.raiseError(new UnsupportedOperationException("purgeExpiredSessions"))
    override def authenticator(jwt: JwtToken): JwtClaim => IO[Option[User.Existing]] =
      _ =>
        if jwt == activeToken then IO.pure(Some(TestData.existingUser))
        else if jwt == revokedToken then IO.raiseError(AuthError.UnknownSession)
        else IO.pure(None)

  private val app = SessionAuthMiddleware[IO](authConfig, authService)(AuthedRoutes.of[User.Existing, IO] { case GET -> Root / "me" as user =>
    Ok(user.name.toString)
  }).orNotFound

  private def call(token: Option[JwtToken]): Response[IO] =
    val request = Request[IO](GET, uri"/me")
    app.run(token.fold(request)(t => request.putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, t.value))))).unsafeRunSync()

  describe("SessionAuthMiddleware") {
    it("should let a token with an active session through") {
      call(Some(activeToken)).status shouldBe Status.Ok
    }
    it("should answer 401 with a bearer challenge when the token has no active session") {
      val response = call(Some(revokedToken))
      response.status shouldBe Status.Unauthorized
      response.headers.get[`WWW-Authenticate`].map(_.values.head.scheme) shouldBe Some("Bearer")
    }
    it("should answer 403 when the bearer token is missing") {
      call(None).status shouldBe Status.Forbidden
    }
    it("should answer 403 when the token signature is invalid") {
      call(Some(forgedToken)).status shouldBe Status.Forbidden
    }
    it("should answer 403 when the token user is unknown") {
      call(Some(unknownToken)).status shouldBe Status.Forbidden
    }
  }
