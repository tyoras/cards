package io.tyoras.cards.server

import cats.effect.{Async, Resource}
import cats.syntax.all.*
import io.tyoras.cards.server.endpoints.{Endpoint, ErrorHandling as CustomErrorHandling}
import org.http4s.HttpApp
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.implicits.*
import org.http4s.server.Router
import org.http4s.server.middleware.{CORS, ErrorHandling, Logger}
import com.comcast.ip4s.*
import dev.profunktor.auth.JwtAuthMiddleware
import dev.profunktor.auth.jwt.JwtAuth
import fs2.io.net.Network
import io.tyoras.cards.domain.auth.AuthService
import io.tyoras.cards.domain.auth.config.AuthConfig
import io.tyoras.cards.domain.user.model.User
import io.tyoras.cards.server.config.HttpConfig
import io.tyoras.cards.server.healtcheck.ServerHealthMonitor
import org.http4s.server.websocket.WebSocketBuilder2

import scala.util.chaining.*

trait Server[F[_]]:
  def serve: Resource[F, Unit]

object Server:
  def of[F[_] : Async : Network](config: HttpConfig, httpWSApp: HttpWsApp[F], healthMonitor: ServerHealthMonitor[F]): Server[F] = new Server[F] {
    override val serve: Resource[F, Unit] =
      EmberServerBuilder
        .default[F]
        .withHostOption(Host.fromString(config.host))
        .withPort(Port.fromInt(config.port).getOrElse(Port.Wildcard))
        .withHttpWebSocketApp(httpWSApp)
        .build
        .void
        .evalTap(_ => healthMonitor.serverLivenessProbe.up)
        .onFinalize(healthMonitor.serverLivenessProbe.down)
  }

  type HttpWsApp[F[_]] = WebSocketBuilder2[F] => HttpApp[F]
  object HttpWsApp:
    def of[F[_] : Async](
        httpConfig: HttpConfig,
        authConfig: AuthConfig,
        authService: AuthService[F]
    )(authEndpoint: Endpoint[F], first: Endpoint[F], remaining: Endpoint[F]*): HttpWsApp[F] = wsBuilder =>
      val jwtAuth        = JwtAuth.hmac(authConfig.secretKey.toCharArray, authConfig.hmacAlgo)
      val authMiddleware = JwtAuthMiddleware[F, User.Existing](jwtAuth, authService.authenticator)
      val corsMiddleware = httpConfig.corsAllowedOrigins.toSeq match
        case Nil            => CORS.policy // empty means all origins are allowed
        case allowedOrigins => CORS.policy.withAllowOriginHost(allowedOrigins.contains)
      val all          = first +: remaining
      val authRoutes   = authEndpoint.routes.pipe(corsMiddleware.apply)
      val authedRoutes = all.map(_.authedRoutes).reduceLeft(_ <+> _).pipe(authMiddleware).pipe(corsMiddleware.apply)
      val httpRoutes   = (all.map(_.routes).reduceLeft(_ <+> _) <+> authedRoutes).pipe(corsMiddleware.apply)
      val wsRoutes     = all.map(_.wsRoutes(wsBuilder)).reduceLeft(_ <+> _).pipe(corsMiddleware.apply)
      Router(
        "api"  -> httpRoutes,
        "auth" -> authRoutes,
        "ws"   -> wsRoutes
      ).orNotFound.pipe(ErrorHandling.Custom.recoverWith(_)(CustomErrorHandling.defaultErrorHandler)).pipe(Logger.httpApp(logHeaders = true, logBody = true))

  object AdminHttpApp:
    def of[F[_] : Async](healthEndpoint: Endpoint[F]): HttpApp[F] =
      Router(
        "admin" -> healthEndpoint.routes
      ).orNotFound.pipe(ErrorHandling.Custom.recoverWith(_)(CustomErrorHandling.defaultErrorHandler))
