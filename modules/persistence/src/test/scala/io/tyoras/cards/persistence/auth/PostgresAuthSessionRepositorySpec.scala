package io.tyoras.cards.persistence.auth

import cats.effect.IO
import cats.syntax.all.*
import dev.profunktor.auth.jwt.JwtToken
import io.tyoras.cards.domain.auth.AuthSessionRepository
import io.tyoras.cards.domain.auth.model.AuthSession
import io.tyoras.cards.domain.auth.model.AuthSession.TokenHash
import io.tyoras.cards.domain.user.UserRepository
import io.tyoras.cards.domain.user.model.User
import io.tyoras.cards.persistence.{PersistenceError, PgIntegrationTest}
import io.tyoras.cards.persistence.user.PostgresUserRepository
import org.scalatest.BeforeAndAfterEach
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory

import java.time.{ZoneOffset, ZonedDateTime}
import java.util.UUID

class PostgresAuthSessionRepositorySpec extends PgIntegrationTest with BeforeAndAfterEach:

  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val now           = ZonedDateTime.now(ZoneOffset.UTC)
  private val playerId      = User.ID(UUID.randomUUID())
  private val otherPlayerId = User.ID(UUID.randomUUID())
  private val player        = User.Data(User.Name("Julio"), User.About("Cool cat"))
  private val otherPlayer   = User.Data(User.Name("Tyrion"), User.About("Great cat"))

  private val activeHash  = TokenHash.of(JwtToken("active-token"))
  private val expiredHash = TokenHash.of(JwtToken("expired-token"))
  private val otherHash   = TokenHash.of(JwtToken("other-token"))

  private val activeSession  = AuthSession.Data(activeHash, playerId, now.plusHours(1))
  private val expiredSession = AuthSession.Data(expiredHash, playerId, now.minusHours(1))
  private val otherSession   = AuthSession.Data(otherHash, otherPlayerId, now.plusHours(1))

  private def userRepo: IO[UserRepository[IO]] = PostgresUserRepository.of(sessionPool)

  private def initPgRepo: IO[AuthSessionRepository[IO]] = PostgresAuthSessionRepository.of(sessionPool)

  /** Inserts both players and the given sessions, then returns the session repository */
  private def withSessions(sessions: AuthSession.Data*): IO[AuthSessionRepository[IO]] =
    for
      users <- userRepo
      _     <- users.insert(player, withId = playerId.some)
      _     <- users.insert(otherPlayer, withId = otherPlayerId.some)
      repo  <- initPgRepo
      _     <- sessions.toList.traverse(repo.insert)
    yield repo

  override protected def beforeEach(): Unit =
    // cascading delete will remove everything else
    userRepo.flatMap(_.deleteAll).unsafeRunSync()

  "PostgresAuthSessionRepository" when {
    "inserting a session" should {
      "return the created session" in {
        withSessions().flatMap(_.insert(activeSession)).asserting { created =>
          created.userId shouldBe playerId
          created.tokenHash.toSeq shouldBe activeHash.toSeq
          created.expiresAt.toInstant.toEpochMilli shouldBe activeSession.expiresAt.toInstant.toEpochMilli
        }
      }
      "return an error when the token is already stored" in {
        withSessions(activeSession)
          .flatMap(_.insert(activeSession).attempt)
          .asserting(_ shouldBe Left(PersistenceError("already_exist", "Auth session already exist")))
      }
    }

    "checking if a session is active" should {
      "find an inserted session" in
        withSessions(activeSession).flatMap(_.isActive(activeHash, playerId, now)).asserting(_ shouldBe true)
      "not find an unknown token" in
        withSessions(activeSession).flatMap(_.isActive(otherHash, playerId, now)).asserting(_ shouldBe false)
      "not find a session belonging to another user" in
        withSessions(activeSession).flatMap(_.isActive(activeHash, otherPlayerId, now)).asserting(_ shouldBe false)
      "not find an expired session" in
        withSessions(expiredSession).flatMap(_.isActive(expiredHash, playerId, now)).asserting(_ shouldBe false)
    }

    "deleting a session by token hash" should {
      "only remove the session of that token" in {
        val otherDeviceHash    = TokenHash.of(JwtToken("other-device-token"))
        val otherDeviceSession = AuthSession.Data(otherDeviceHash, playerId, now.plusHours(1))
        for
          repo        <- withSessions(activeSession, otherDeviceSession, otherSession)
          _           <- repo.deleteByTokenHash(activeHash, playerId)
          deleted     <- repo.isActive(activeHash, playerId, now)
          otherDevice <- repo.isActive(otherDeviceHash, playerId, now)
          other       <- repo.isActive(otherHash, otherPlayerId, now)
        yield
          deleted shouldBe false
          otherDevice shouldBe true
          other shouldBe true
      }
      "keep the session when it belongs to another user" in {
        for
          repo  <- withSessions(activeSession)
          _     <- repo.deleteByTokenHash(activeHash, otherPlayerId)
          found <- repo.isActive(activeHash, playerId, now)
        yield found shouldBe true
      }
      "do nothing when the token is unknown" in {
        for
          repo  <- withSessions(activeSession)
          _     <- repo.deleteByTokenHash(otherHash, playerId)
          found <- repo.isActive(activeHash, playerId, now)
        yield found shouldBe true
      }
    }

    "deleting the sessions of a user" should {
      "only remove that user sessions" in {
        for
          repo   <- withSessions(activeSession, otherSession)
          _      <- repo.deleteByUserId(playerId)
          player <- repo.isActive(activeHash, playerId, now)
          other  <- repo.isActive(otherHash, otherPlayerId, now)
        yield
          player shouldBe false
          other shouldBe true
      }
    }

    "deleting the expired sessions" should {
      "keep the active ones" in {
        for
          repo    <- withSessions(activeSession, expiredSession)
          _       <- repo.deleteExpired(now)
          active  <- repo.isActive(activeHash, playerId, now)
          expired <- repo.isActive(expiredHash, playerId, now.minusHours(2))
        yield
          active shouldBe true
          expired shouldBe false
      }
    }

    "deleting a user" should {
      "remove their sessions" in {
        for
          repo  <- withSessions(activeSession)
          users <- userRepo
          _     <- users.deleteAll
          found <- repo.isActive(activeHash, playerId, now)
        yield found shouldBe false
      }
    }

    "deleting all sessions" should {
      "remove every session" in {
        for
          repo   <- withSessions(activeSession, otherSession)
          _      <- repo.deleteAll
          player <- repo.isActive(activeHash, playerId, now)
          other  <- repo.isActive(otherHash, otherPlayerId, now)
        yield
          player shouldBe false
          other shouldBe false
      }
    }
  }
