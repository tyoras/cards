package io.tyoras.cards.tests.domain.auth

import cats.effect.{IO, Ref}
import cats.effect.testing.scalatest.AsyncIOSpec
import dev.profunktor.auth.jwt.JwtToken
import fs2.Stream
import io.github.iltotore.iron.autoRefine
import io.circe.syntax.*
import io.tyoras.cards.domain.auth.{AuthService, AuthSessionRepository, JWTGenerator, JwtExpiration, UserAuthRepository}
import io.tyoras.cards.domain.auth.config.AuthConfig
import io.tyoras.cards.domain.auth.model.*
import io.tyoras.cards.domain.user.UserService
import io.tyoras.cards.domain.user.model.User
import io.tyoras.cards.util.crypto.Argon2Hasher
import io.tyoras.cards.util.crypto.Argon2Hasher.Hashed
import io.tyoras.cards.tests.{pick, userIdGen}
import org.scalatest.EitherValues
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AsyncWordSpec
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory
import pdi.jwt.JwtClaim

import java.nio.charset.StandardCharsets.UTF_8
import java.time.ZonedDateTime
import scala.concurrent.duration.*

import pl.iterators.kebs.circe.snakified.given

class AuthServiceSpec extends AsyncWordSpec with AsyncIOSpec with Matchers with EitherValues:

  private given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val now  = ZonedDateTime.now()
  private val user = User.Existing(
    userIdGen.pick,
    now,
    now,
    User.Data(User.Name("Alice"), User.About("A test user"))
  )
  private val password     = Password("correct-password")
  private val passwordSalt = Array[Byte](1, 2, 3, 4)
  private val config       = AuthConfig("test-secret-key-that-is-at-least-32-bytes-long", TokenExpiration.assume(5.minutes))
  private val dummyToken   = JwtToken("dummy-token")

  private val hasher: Argon2Hasher[IO] = new Argon2Hasher[IO]:
    override def hash(password: String, salt: Option[Array[Byte]]): IO[Hashed] =
      IO.pure(Hashed(password.getBytes(UTF_8), salt.getOrElse(passwordSalt)))

    override def verify(password: String, hashed: Hashed): IO[Boolean] =
      hash(password, Some(hashed.salt)).map(_.hash.sameElements(hashed.hash))

  private val jwtExpiration: JwtExpiration[IO]   = (claim, _) => IO.pure(claim)
  private val realJwtGenerator: JWTGenerator[IO] = JWTGenerator.make(jwtExpiration, config)

  private def credentials(forUser: User.Existing, passwordHash: String = password): UserAuth.Existing =
    UserAuth.Existing(
      now,
      now,
      UserAuth.Data(
        forUser.id,
        UserAuth.PasswordHashBytes.assume(passwordHash.getBytes(UTF_8)),
        UserAuth.PasswordSaltBytes.assume(passwordSalt)
      )
    )

  /** Considers every token as having an active session */
  private val alwaysActiveSessions: AuthSessionRepository[IO] = new AuthSessionRepository[IO]:
    override def insert(session: AuthSession.Data): IO[AuthSession.Existing]                                  = IO.pure(AuthSession.Existing(now, session))
    override def isActive(tokenHash: AuthSession.TokenHash, userId: User.ID, now: ZonedDateTime): IO[Boolean] = IO.pure(true)
    override def deleteByTokenHash(tokenHash: AuthSession.TokenHash, userId: User.ID): IO[Unit]               = IO.unit
    override def deleteByUserId(userId: User.ID): IO[Unit]                                                    = IO.unit
    override def deleteExpired(now: ZonedDateTime): IO[Unit]                                                  = IO.unit
    override def deleteAll: IO[Unit]                                                                          = IO.unit

  private class InMemorySessions(val sessions: Ref[IO, List[AuthSession.Data]], failPurge: Boolean) extends AuthSessionRepository[IO]:
    override def insert(session: AuthSession.Data): IO[AuthSession.Existing] =
      sessions.update(_ :+ session).as(AuthSession.Existing(now, session))
    override def isActive(tokenHash: AuthSession.TokenHash, userId: User.ID, now: ZonedDateTime): IO[Boolean] =
      sessions.get.map(_.exists(s => s.tokenHash.toSeq == tokenHash.toSeq && s.userId == userId && s.expiresAt.isAfter(now)))
    override def deleteByTokenHash(tokenHash: AuthSession.TokenHash, userId: User.ID): IO[Unit] =
      sessions.update(_.filterNot(s => s.tokenHash.toSeq == tokenHash.toSeq && s.userId == userId))
    override def deleteByUserId(userId: User.ID): IO[Unit]   = sessions.update(_.filterNot(_.userId == userId))
    override def deleteExpired(now: ZonedDateTime): IO[Unit] =
      if failPurge then IO.raiseError(new RuntimeException("purge failed")) else sessions.update(_.filter(_.expiresAt.isAfter(now)))
    override def deleteAll: IO[Unit] = sessions.set(Nil)

  private def inMemorySessions(initial: List[AuthSession.Data] = Nil, failPurge: Boolean = false): IO[InMemorySessions] =
    Ref.of[IO, List[AuthSession.Data]](initial).map(InMemorySessions(_, failPurge))

  private def makeService(
      users: List[User.Existing] = List(user),
      userCredentials: List[UserAuth.Existing] = List(credentials(user)),
      jwtGenerator: JWTGenerator[IO] = (_: User.Existing) => IO.pure(dummyToken),
      sessionRepository: AuthSessionRepository[IO] = alwaysActiveSessions
  ): IO[AuthService[IO]] =
    val userService: UserService[IO] = new UserService[IO]:
      override def create(data: User.Data, withId: Option[User.ID]): IO[User.Existing] =
        IO.raiseError(new UnsupportedOperationException("create"))

      override def readById(id: User.ID): IO[Option[User.Existing]] =
        IO.pure(users.find(_.id == id))

      override def readByName(name: User.Name): IO[Option[User.Existing]] =
        IO.pure(users.find(_.name == name))

      override def readManyById(ids: List[User.ID]): IO[List[User.Existing]] =
        IO.pure(users.filter(u => ids.contains(u.id)))

      override def readManyByPartialName(name: User.Name): IO[List[User.Existing]] =
        IO.pure(users.filter(_.name.contains(name)))

      override def readAll: Stream[IO, User.Existing] =
        Stream.emits(users)

      override def update(existing: User.Existing): IO[User.Existing] =
        IO.pure(existing)

      override def delete(existing: User.Existing): IO[Unit] =
        IO.unit

      override def deleteMany(existing: List[User.Existing]): IO[Unit] =
        IO.unit

      override def deleteAll: IO[Unit] =
        IO.unit

    val repository: UserAuthRepository[IO] = new UserAuthRepository[IO]:
      override def insert(auth: UserAuth.Data): IO[UserAuth.Existing] =
        IO.raiseError(new UnsupportedOperationException("insert"))

      override def readByUserId(userId: User.ID): IO[Option[UserAuth.Existing]] =
        IO.pure(userCredentials.find(_.userId == userId))

      override def update(auth: UserAuth.Existing): IO[UserAuth.Existing] =
        IO.raiseError(new UnsupportedOperationException("update"))

      override def delete(auth: UserAuth.Existing): IO[Unit] =
        IO.unit

      override def deleteAll: IO[Unit] =
        IO.unit

    AuthService.make(userService, jwtGenerator, hasher, repository, sessionRepository, config)

  "AuthService" should {
    "return the user and a token when the supplied password is correct" in {
      for
        service <- makeService()
        result  <- service.login(LoginAttempt(user.name, password))
      yield result shouldBe LoginSuccess(dummyToken, user)
    }

    "fail login for an unknown username" in {
      val unknownName = User.Name("Nobody")
      for
        service <- makeService()
        result  <- service.login(LoginAttempt(unknownName, password)).attempt
      yield result.left.value shouldBe AuthError.UnknownUser(unknownName)
    }

    "fail login when the user has no stored credentials" in {
      for
        service <- makeService(userCredentials = Nil)
        result  <- service.login(LoginAttempt(user.name, password)).attempt
      yield result.left.value shouldBe AuthError.LoginFailure(user.id, "missing credentials")
    }

    "fail login when the password does not match the stored hash" in {
      val wrongPassword = Password("incorrect-password")
      for
        service <- makeService()
        result  <- service.login(LoginAttempt(user.name, wrongPassword)).attempt
      yield result.left.value shouldBe AuthError.LoginFailure(user.id, "wrong password")
    }

    "resolve a valid user claim with the authenticator" in {
      for
        service <- makeService()
        result  <- service.authenticator(dummyToken)(JwtClaim(UserClaim(user.id).asJson.noSpaces))
      yield result shouldBe Some(user)
    }

    "return no user for a malformed claim" in {
      for
        service <- makeService()
        result  <- service.authenticator(dummyToken)(JwtClaim("not-json"))
      yield result shouldBe None
    }

    "authenticate a signed token and return its user" in {
      for
        service <- makeService(jwtGenerator = realJwtGenerator)
        token   <- realJwtGenerator.create(user)
        result  <- service.authenticate(token)
      yield result shouldBe user
    }

    "reject a token that cannot be decoded" in {
      for
        service <- makeService()
        result  <- service.authenticate(JwtToken("not-a-valid-jwt")).attempt
      yield result.left.value should matchPattern { case AuthError.InvalidToken(_) => }
    }

    "fail authentication when a valid token refers to an unknown user" in {
      val missingUser = user.copy(id = userIdGen.pick)
      for
        service <- makeService(users = Nil, userCredentials = Nil, jwtGenerator = realJwtGenerator)
        token   <- realJwtGenerator.create(missingUser)
        result  <- service.authenticate(token).attempt
      yield result.left.value shouldBe AuthError.UnknownUser(User.Name("user from jwt"))
    }
  }

  "AuthService sessions" should {
    "store the session of the issued token on login" in {
      for
        sessions <- inMemorySessions()
        service  <- makeService(sessionRepository = sessions)
        before   <- IO.realTimeInstant
        result   <- service.login(LoginAttempt(user.name, password))
        stored   <- sessions.sessions.get
      yield
        stored should have size 1
        stored.head.userId shouldBe user.id
        stored.head.tokenHash.toSeq shouldBe AuthSession.TokenHash.of(result.token).toSeq
        stored.head.expiresAt.toInstant.isAfter(before.plusSeconds(4.minutes.toSeconds)) shouldBe true
    }

    "purge only the expired sessions" in {
      val expired = AuthSession.Data(AuthSession.TokenHash.of(JwtToken("old-token")), user.id, now.minusDays(1))
      val active  = AuthSession.Data(AuthSession.TokenHash.of(JwtToken("active-token")), user.id, now.plusDays(1))
      for
        sessions <- inMemorySessions(List(expired, active))
        service  <- makeService(sessionRepository = sessions)
        _        <- service.purgeExpiredSessions
        stored   <- sessions.sessions.get
      yield stored shouldBe List(active)
    }

    "report a purge failure" in {
      for
        sessions <- inMemorySessions(failPurge = true)
        service  <- makeService(sessionRepository = sessions)
        result   <- service.purgeExpiredSessions.attempt
      yield result.left.value.getMessage shouldBe "purge failed"
    }

    "authenticate a token issued by login" in {
      for
        sessions <- inMemorySessions()
        service  <- makeService(jwtGenerator = realJwtGenerator, sessionRepository = sessions)
        login    <- service.login(LoginAttempt(user.name, password))
        result   <- service.authenticate(login.token)
      yield result shouldBe user
    }

    "reject a valid token without session" in {
      for
        sessions <- inMemorySessions()
        service  <- makeService(jwtGenerator = realJwtGenerator, sessionRepository = sessions)
        token    <- realJwtGenerator.create(user)
        result   <- service.authenticate(token).attempt
      yield result.left.value shouldBe AuthError.UnknownSession
    }

    "reject a valid token whose session belongs to another user" in {
      for
        token    <- realJwtGenerator.create(user)
        sessions <- inMemorySessions(List(AuthSession.Data(AuthSession.TokenHash.of(token), userIdGen.pick, now.plusDays(1))))
        service  <- makeService(jwtGenerator = realJwtGenerator, sessionRepository = sessions)
        result   <- service.authenticate(token).attempt
      yield result.left.value shouldBe AuthError.UnknownSession
    }

    "reject a valid token whose session is expired" in {
      for
        token    <- realJwtGenerator.create(user)
        sessions <- inMemorySessions(List(AuthSession.Data(AuthSession.TokenHash.of(token), user.id, now.minusSeconds(1))))
        service  <- makeService(jwtGenerator = realJwtGenerator, sessionRepository = sessions)
        result   <- service.authenticate(token).attempt
      yield result.left.value shouldBe AuthError.UnknownSession
    }

    "reject a token after its user sessions are revoked" in {
      for
        sessions <- inMemorySessions()
        service  <- makeService(jwtGenerator = realJwtGenerator, sessionRepository = sessions)
        login    <- service.login(LoginAttempt(user.name, password))
        _        <- sessions.deleteByUserId(user.id)
        result   <- service.authenticate(login.token).attempt
      yield result.left.value shouldBe AuthError.UnknownSession
    }

    "reject a token after logout" in {
      for
        sessions <- inMemorySessions()
        service  <- makeService(jwtGenerator = realJwtGenerator, sessionRepository = sessions)
        login    <- service.login(LoginAttempt(user.name, password))
        before   <- service.authenticate(login.token)
        _        <- service.logout(login.token, user.id)
        result   <- service.authenticate(login.token).attempt
      yield
        before shouldBe user
        result.left.value shouldBe AuthError.UnknownSession
    }

    "only revoke the session of the given token on logout" in {
      val loggedOut = AuthSession.Data(AuthSession.TokenHash.of(dummyToken), user.id, now.plusDays(1))
      val remaining = AuthSession.Data(AuthSession.TokenHash.of(JwtToken("other-device-token")), user.id, now.plusDays(1))
      for
        sessions <- inMemorySessions(List(loggedOut, remaining))
        service  <- makeService(sessionRepository = sessions)
        _        <- service.logout(dummyToken, user.id)
        stored   <- sessions.sessions.get
      yield stored shouldBe List(remaining)
    }

    "not revoke the session of another user on logout" in {
      val otherUserSession = AuthSession.Data(AuthSession.TokenHash.of(dummyToken), userIdGen.pick, now.plusDays(1))
      for
        sessions <- inMemorySessions(List(otherUserSession))
        service  <- makeService(sessionRepository = sessions)
        _        <- service.logout(dummyToken, user.id)
        stored   <- sessions.sessions.get
      yield stored shouldBe List(otherUserSession)
    }
  }
