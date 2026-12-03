package io.tyoras.cards.domain.auth

import io.tyoras.cards.domain.auth.model.AuthSession
import io.tyoras.cards.domain.auth.model.AuthSession.TokenHash
import io.tyoras.cards.domain.user.model.User

import java.time.ZonedDateTime

trait AuthSessionRepository[F[_]]:
  def insert(session: AuthSession.Data): F[AuthSession.Existing]

  def isActive(tokenHash: TokenHash, userId: User.ID, now: ZonedDateTime): F[Boolean]

  def deleteByTokenHash(tokenHash: TokenHash, userId: User.ID): F[Unit]

  def deleteByUserId(userId: User.ID): F[Unit]

  def deleteExpired(now: ZonedDateTime): F[Unit]

  def deleteAll: F[Unit]
