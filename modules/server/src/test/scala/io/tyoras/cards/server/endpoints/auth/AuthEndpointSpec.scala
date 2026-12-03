package io.tyoras.cards.server.endpoints.auth

import org.http4s.Method.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.dsl.io.*
import io.tyoras.cards.server.endpoints.EndpointSpec
import io.tyoras.cards.shared.endpoint.auth.Payloads
import io.tyoras.cards.shared.endpoint.auth.Payloads.Request.Login.given
import org.http4s.HttpRoutes
import cats.effect.IO
import dev.profunktor.auth.jwt.JwtToken
import io.tyoras.cards.domain.auth.{JWTGenerator, JwtExpiration}
import io.tyoras.cards.domain.user.model.User
import pl.iterators.baklava.EmptyBody
import cats.syntax.all.*
import io.tyoras.cards.server.endpoints.utils.{TestAuthService, TestData, TestHttpApp}
import org.http4s.circe.*
import io.tyoras.cards.shared.endpoint.ErrorPayloads.Response.ApiMessage

class AuthEndpointSpec extends EndpointSpec:

  override lazy val testedRoutes: HttpRoutes[IO] =
    AuthEndpoint.of[IO](new TestAuthService).flatMap(TestHttpApp.of(_, TestData.existingUser)).unsafeRunSync()

  private lazy val validToken: JwtToken =
    JwtExpiration.make[IO].flatMap(JWTGenerator.make(_, TestHttpApp.authConfig).create(TestData.existingUser)).unsafeRunSync()

  /** Run a test against a fresh app and the auth service it uses */
  private def withEnv[A](test: (HttpRoutes[IO], TestAuthService) => A): A =
    val authService = new TestAuthService
    val routes      = AuthEndpoint.of[IO](authService).flatMap(TestHttpApp.of(_, TestData.existingUser, authService)).unsafeRunSync()
    test(routes, authService)

  path(path = "/auth/login")(
    supports(
      POST,
      pathParameters = (),
      description = "Login a user",
      summary = "Authenticate a user",
      tags = Seq("auth")
    )(
      onRequest(body = Payloads.Request.Login(username = "test".some, password = "password".some))
        .respondsWith[Payloads.Response.SuccessfulLogin](Ok, description = "Return user ID and auth token")
        .assert { ctx =>
          val response = ctx.performRequest(testedRoutes)

          response.body shouldBe Payloads.Response.SuccessfulLogin(TestData.existingUserAuthToken, TestData.existingUser.id)
        },
      onRequest(body = Payloads.Request.Login(username = "nonexistent".some, password = "wrongpassword".some))
        .respondsWith[EmptyBody](Forbidden, description = "Return 403 for invalid credentials")
        .assert { ctx =>
          val response = ctx.performRequest(testedRoutes)

          response.status.code shouldBe 403
        },
      onRequest(body = Payloads.Request.Login(username = None, password = "password".some))
        .respondsWith[ApiMessage](UnprocessableContent, description = "Return 422 when the payload is invalid")
        .assert { ctx =>
          val response = ctx.performRequest(testedRoutes)

          response.status.code shouldBe 422
          response.body.errors.map(_.field) should contain("username")
        }
    )
  )

  path(path = "/auth/logout")(
    supports(
      DELETE,
      description = "Logout the authenticated user by revoking the auth token of the request",
      summary = "Logout a user",
      securitySchemes = Seq(bearerScheme),
      tags = Seq("auth")
    )(
      onRequest(security = bearer(validToken.value)).respondsWith[EmptyBody](NoContent, description = "The auth token has been revoked").assert { ctx =>
        withEnv { (routes, authService) =>
          ctx.performRequest(routes).status.code shouldBe 204
          authService.logouts.get.unsafeRunSync() shouldBe List(validToken -> TestData.existingUser.id)
        }
      },
      onRequest(security = invalidToken).respondsWith[AuthFailure](Forbidden, description = "Return 403 when the auth token is invalid").assert { ctx =>
        withEnv { (routes, authService) =>
          ctx.performRequest(routes).status.code shouldBe 403
          authService.logouts.get.unsafeRunSync() shouldBe empty
        }
      },
      onRequest(security = expiredToken).respondsWith[AuthFailure](Forbidden, description = "Return 403 when the auth token is expired").assert { ctx =>
        withEnv { (routes, authService) =>
          ctx.performRequest(routes).status.code shouldBe 403
          authService.logouts.get.unsafeRunSync() shouldBe empty
        }
      }
    )
  )
