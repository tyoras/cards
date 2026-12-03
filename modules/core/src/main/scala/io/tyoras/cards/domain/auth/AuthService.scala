package io.tyoras.cards.domain.auth
import cats.effect.{Clock, Sync}
import io.tyoras.cards.domain.user.UserService
import io.tyoras.cards.domain.user.model.User
import cats.syntax.all.*
import dev.profunktor.auth.jwt.*
import io.chrisdavenport.cats.effect.time.implicits.*
import io.circe.parser.decode
import io.tyoras.cards.domain.auth.config.AuthConfig
import io.tyoras.cards.domain.auth.model.{AuthError, AuthSession, LoginAttempt, LoginSuccess, UserClaim}
import io.tyoras.cards.util.crypto.Argon2Hasher
import io.tyoras.cards.util.logging.syntax.*
import org.typelevel.log4cats.LoggerFactory
import pdi.jwt.JwtClaim
import pdi.jwt.exceptions.JwtException
import pl.iterators.kebs.circe.snakified.given

trait AuthService[F[_]]:
  def login(attempt: LoginAttempt): F[LoginSuccess]
  def logout(jwt: JwtToken, userId: User.ID): F[Unit]
  def authenticator(jwt: JwtToken): JwtClaim => F[Option[User.Existing]]
  def authenticate(jwt: JwtToken): F[User.Existing]
  def purgeExpiredSessions: F[Unit]

object AuthService:
  def make[F[_] : Sync : LoggerFactory](
      userService: UserService[F],
      jwtGenerator: JWTGenerator[F],
      hasher: Argon2Hasher[F],
      userAuthRepository: UserAuthRepository[F],
      authSessionRepository: AuthSessionRepository[F],
      authConfig: AuthConfig
  ): F[AuthService[F]] = Sync[F].delay {
    val jwtAuth = JwtAuth.hmac(authConfig.secretKey.toCharArray, authConfig.hmacAlgo)
    new AuthService[F]:
      private val logger = LoggerFactory.getLogger

      override def login(attempt: LoginAttempt): F[LoginSuccess] =
        for
          read           <- userService.readByName(attempt.userName)
          user           <- Sync[F].fromOption(read, AuthError.UnknownUser(attempt.userName))
          foundUserAuth  <- userAuthRepository.readByUserId(user.id)
          userAuth       <- Sync[F].fromOption(foundUserAuth, AuthError.LoginFailure(user.id, "missing credentials"))
          hashedPassword <- hasher.hash(attempt.password, userAuth.passwordSalt.some)
          _              <- AuthError.LoginFailure(user.id, "wrong password").raiseError.unlessA(hashedPassword.hash.sameElements(userAuth.passwordHash))
          token          <- jwtGenerator.create(user)
          now            <- Clock[F].getZonedDateTimeUTC
          _              <- authSessionRepository.insert(AuthSession.Data(AuthSession.TokenHash.of(token), user.id, now.plusNanos(authConfig.exp.toNanos)))
          _              <- logger.info(user.id.ctx(userIdKey))(s"User logged in successfully")
        yield LoginSuccess(token, user)

      override def logout(jwt: JwtToken, userId: User.ID): F[Unit] =
        val tokenHash = AuthSession.TokenHash.of(jwt)
        authSessionRepository.deleteByTokenHash(tokenHash, userId)
          <* logger.info(userId.ctx(userIdKey))("User logged out - token revoked")

      override def authenticator(jwt: JwtToken): JwtClaim => F[Option[User.Existing]] =
        (claim: JwtClaim) =>
          decode[UserClaim](claim.content).fold(
            _ => none[User.Existing].pure,
            content =>
              for
                now    <- Clock[F].getZonedDateTimeUTC
                active <- authSessionRepository.isActive(AuthSession.TokenHash.of(jwt), content.userId, now)
                _      <- AuthError.UnknownSession.raiseError.unlessA(active)
                user   <- userService.readById(content.userId)
              yield user
          )

      override def authenticate(jwt: JwtToken): F[User.Existing] =
        jwtDecode(jwt, jwtAuth)
          .flatMap(authenticator(jwt))
          .flatMap(Sync[F].fromOption(_, AuthError.UnknownUser(User.Name.applyUnsafe("user from jwt"))))
          .adaptError { case e: JwtException =>
            AuthError.InvalidToken(e.getMessage)
          }

      override def purgeExpiredSessions: F[Unit] =
        for
          now <- Clock[F].getZonedDateTimeUTC
          _   <- authSessionRepository.deleteExpired(now)
          _   <- logger.info(s"Purged expired auth sessions at $now")
        yield ()
  }
