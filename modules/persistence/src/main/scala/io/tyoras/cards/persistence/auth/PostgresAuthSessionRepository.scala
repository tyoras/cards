package io.tyoras.cards.persistence.auth

import cats.effect.{Resource, Sync}
import cats.syntax.all.*
import io.tyoras.cards.domain.auth.AuthSessionRepository
import io.tyoras.cards.domain.auth.model.AuthSession
import io.tyoras.cards.domain.auth.model.AuthSession.TokenHash
import io.tyoras.cards.domain.user.model.User
import io.tyoras.cards.persistence.PersistenceError
import org.typelevel.log4cats.LoggerFactory
import skunk.*

import java.time.ZonedDateTime

object PostgresAuthSessionRepository:
  def of[F[_] : Sync : LoggerFactory](sessionPool: Resource[F, Session[F]]): F[AuthSessionRepository[F]] = Sync[F].delay {
    new AuthSessionRepository[F] {

      private val logger = LoggerFactory.getLogger

      override def insert(data: AuthSession.Data): F[AuthSession.Existing] =
        sessionPool.use { session =>
          val daoData = AuthSessionDAO.Data.fromDomain(data)
          session
            .prepareR(SessionStatements.Insert.one)
            .use(_.unique(daoData))
            .flatMap(_.toDomainF)
            .onError(e => logger.error(e)(s"Failed to insert auth for user ${data.userId}"))
            .adaptErr {
              case SqlState.UniqueViolation(ex) =>
                PersistenceError("already_exist", "Auth session already exist")
              case e =>
                PersistenceError("unexpected_error", "Failed to insert auth session")
            }
        }

      override def isActive(tokenHash: TokenHash, userId: User.ID, now: ZonedDateTime): F[Boolean] =
        sessionPool
          .use(_.prepareR(SessionStatements.Select.isActive).use(_.unique((tokenHash: Array[Byte], userId.unwrap, now))))
          .onError(logger.error(_)(s"Failed to check auth session for user $userId"))
          .adaptErr(_ => PersistenceError("unexpected_error", "Failed to check auth session"))

      def deleteByTokenHash(tokenHash: TokenHash, userId: User.ID): F[Unit] =
        sessionPool
          .use(_.prepareR(SessionStatements.Delete.byTokenHash).use(_.execute(tokenHash, userId.unwrap)))
          .void
          .onError(logger.error(_)(s"Failed to delete auth sessions by token for user $userId"))
          .adaptErr(_ => PersistenceError("unexpected_error", "Failed to delete auth sessions by token"))

      override def deleteByUserId(userId: User.ID): F[Unit] =
        sessionPool
          .use(_.prepareR(SessionStatements.Delete.byUserId).use(_.execute(userId.unwrap)))
          .void
          .onError(logger.error(_)(s"Failed to delete auth sessions for user $userId"))
          .adaptErr(_ => PersistenceError("unexpected_error", "Failed to delete auth sessions by user id"))

      override def deleteExpired(now: ZonedDateTime): F[Unit] =
        sessionPool
          .use(_.prepareR(SessionStatements.Delete.expired).use(_.execute(now)))
          .void
          .onError(logger.error(_)("Failed to delete expired auth sessions"))
          .adaptErr(_ => PersistenceError("unexpected_error", "Failed to delete expired auth sessions"))

      override def deleteAll: F[Unit] =
        sessionPool
          .use(_.execute(SessionStatements.Delete.all).void)
          .onError(logger.error(_)("Failed to delete all auth sessions"))
          .adaptErr(_ => PersistenceError("unexpected_error", "Failed to delete all auth sessions"))
    }
  }
