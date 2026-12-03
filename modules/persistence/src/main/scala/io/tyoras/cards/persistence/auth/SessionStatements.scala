package io.tyoras.cards.persistence.auth

import io.tyoras.cards.persistence.codecs.skunk.timestampTZ
import skunk.*
import skunk.codec.all.*
import skunk.implicits.*

import java.time.ZonedDateTime
import java.util.UUID

object SessionStatements:

  object Insert:
    val one: Query[AuthSessionDAO.Data, AuthSessionDAO.Existing] =
      sql"""INSERT INTO auth_session (token_hash, user_id, expires_at)
                  VALUES ${AuthSessionDAO.Data.codec.values}
                  RETURNING created_at, token_hash, user_id, expires_at
                  """.query(AuthSessionDAO.Existing.codec)

  object Select:
    val isActive: Query[Array[Byte] *: UUID *: ZonedDateTime *: EmptyTuple, Boolean] =
      sql"""SELECT EXISTS(
                   SELECT 1 FROM auth_session
                   WHERE token_hash = $bytea AND user_id = $uuid AND expires_at > $timestampTZ
                 )""".query(bool)

  object Delete:
    val all: skunk.Command[Void] =
      sql"""DELETE FROM auth_session""".command

    val byTokenHash: skunk.Command[Array[Byte] *: UUID *: EmptyTuple] =
      sql"""DELETE FROM auth_session WHERE token_hash = $bytea AND user_id = $uuid""".command

    val byUserId: skunk.Command[UUID] =
      sql"""DELETE FROM auth_session WHERE user_id = $uuid""".command

    val expired: skunk.Command[ZonedDateTime] =
      sql"""DELETE FROM auth_session WHERE expires_at <= $timestampTZ""".command
