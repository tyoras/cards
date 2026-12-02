package io.tyoras.cards.persistence.auth

import cats.effect.Sync
import io.tyoras.cards.domain.auth.model.AuthSession
import io.tyoras.cards.domain.auth.model.AuthSession.TokenHash
import io.tyoras.cards.domain.user.model.User
import io.tyoras.cards.persistence.ParsingError
import io.scalaland.chimney.{PartialTransformer, Transformer}
import io.scalaland.chimney.dsl.*
import io.scalaland.chimney.partial.syntax.*
import io.tyoras.cards.persistence.codecs.skunk.timestampTZ
import skunk.*
import skunk.codec.all.*

import java.time.ZonedDateTime
import java.util.UUID
import scala.util.chaining.scalaUtilChainingOps

object AuthSessionDAO:
  case class Data(tokenHash: Array[Byte], userId: UUID, expiresAt: ZonedDateTime):

    import io.tyoras.cards.persistence.auth.AuthSessionDAO.Data.given

    lazy val toDomain: Either[ParsingError, AuthSession.Data] =
      this.transformIntoPartial[AuthSession.Data].asEither.left.map(e => ParsingError.InvalidCombination(s"Error while parsing AuthSession.Data: ${e.errors}"))

  object Data:
    given PartialTransformer[Data, AuthSession.Data] =
      PartialTransformer
        .define[Data, AuthSession.Data]
        .withFieldComputedPartial(_.tokenHash, h => AuthSession.TokenHash.either(h.tokenHash).asResult)
        .withFieldComputed(_.userId, _.userId.pipe(User.ID(_)))
        .buildTransformer
    val codec: Codec[Data]                    = (bytea *: uuid *: timestampTZ).to[Data]
    given Transformer[AuthSession.Data, Data] =
      Transformer.define[AuthSession.Data, Data].withFieldComputed(_.userId, _.userId.unwrap).buildTransformer
    def fromDomain(session: AuthSession.Data): Data = session.transformInto[Data]

  case class Existing(createdAt: ZonedDateTime, data: Data):
    lazy val toDomain: Either[ParsingError, AuthSession.Existing] =
      this
        .transformIntoPartial[AuthSession.Existing]
        .asEither
        .left
        .map(e => ParsingError.InvalidCombination(s"Error while parsing AuthSession.Existing: ${e.errors}"))

    def toDomainF[F[_] : Sync]: F[AuthSession.Existing] = Sync[F].fromEither(this.toDomain)

  object Existing:
    val codec: Codec[Existing]                              = (timestampTZ *: Data.codec).to[Existing]
    def fromDomain(session: AuthSession.Existing): Existing = session.transformInto[Existing]
