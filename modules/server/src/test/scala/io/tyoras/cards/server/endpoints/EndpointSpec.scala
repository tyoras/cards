package io.tyoras.cards.server.endpoints

import org.http4s.{EntityDecoder, HttpRoutes, Request}
import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import pl.iterators.baklava.http4s.BaklavaHttp4s
import pl.iterators.baklava.scalatest.{BaklavaScalatest, ScalatestAsExecution}
import cats.effect.IO
import io.tyoras.cards.domain.game.GameType

import java.time.ZonedDateTime
import cats.effect.unsafe.IORuntime
import dev.profunktor.auth.jwt.JwtToken
import io.circe.Json
import io.tyoras.cards.domain.auth.model.TokenExpiration
import io.tyoras.cards.domain.auth.{JWTGenerator, JwtExpiration}
import io.tyoras.cards.server.endpoints.utils.{TestData, TestHttpApp}

import scala.concurrent.duration.FiniteDuration
import pl.iterators.baklava.{AppliedSecurity, HttpBearer, PrimitiveSchema, Schema, SchemaType, SecurityScheme}
import pl.iterators.kebs.baklava.schema.KebsBaklavaSchema

import java.util.concurrent.TimeUnit.HOURS

trait EndpointSpec
    extends AnyFunSpec with Matchers with BaklavaHttp4s[Unit, Unit, ScalatestAsExecution]
    with BaklavaScalatest[HttpRoutes[IO], BaklavaHttp4s.ToEntityMarshaller, BaklavaHttp4s.FromEntityUnmarshaller] with KebsBaklavaSchema:
  def testedRoutes: HttpRoutes[IO]

  given Schema[JwtToken] = PrimitiveSchema[JwtToken]("JwtToken", SchemaType.StringType, None)

  given Schema[ZonedDateTime] = PrimitiveSchema[ZonedDateTime]("ZonedDateTime", SchemaType.StringType, Some("date-time"))

  /** Raw JSON request body, to send payloads that can't be decoded */
  given Schema[Json] = PrimitiveSchema[Json]("Json", SchemaType.ObjectType, None)

  given Schema[GameType] = PrimitiveSchema[GameType]("GameType", SchemaType.StringType, None)

  implicit override val runtime: IORuntime = IORuntime.global

  override def strictHeaderCheckDefault = false

  override def performRequest(routes: HttpRoutes[IO], request: Request[IO]): HttpResponse =
    routes.orNotFound.run(request).unsafeRunSync()

  val bearer: HttpBearer           = HttpBearer(bearerFormat = "JWT")
  val bearerScheme: SecurityScheme = SecurityScheme("bearer", bearer)

  /** Token rejected by the auth middleware, overriding the valid one given by default to the test requests */
  val invalidToken: AppliedSecurity = bearer("invalid-token")

  /** Token correctly signed for the authenticated user but expired an hour ago */
  lazy val expiredToken: AppliedSecurity =
    val expiredConfig = TestHttpApp.authConfig.copy(exp = TokenExpiration(FiniteDuration(-1, HOURS)))
    JwtExpiration.make[IO].flatMap(JWTGenerator.make(_, expiredConfig).create(TestData.existingUser)).map(t => bearer(t.value)).unsafeRunSync()

  /** Plain text body of the responses rejected by the auth middleware */
  final case class AuthFailure(message: String)
  given Schema[AuthFailure]            = PrimitiveSchema[AuthFailure]("AuthFailure", SchemaType.StringType, None)
  given EntityDecoder[IO, AuthFailure] = EntityDecoder.text[IO].map(AuthFailure(_))
