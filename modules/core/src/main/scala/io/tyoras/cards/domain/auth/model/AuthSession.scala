package io.tyoras.cards.domain.auth.model

import cats.Show
import cats.implicits.toShow
import dev.profunktor.auth.jwt.JwtToken
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import io.tyoras.cards.domain.user.model.User

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.time.ZonedDateTime

sealed abstract class AuthSession:
  protected type thisType <: AuthSession

  def tokenHash: AuthSession.TokenHash
  def userId: User.ID
  def expiresAt: ZonedDateTime

object AuthSession:
  type TokenHash = TokenHash.T
  object TokenHash extends RefinedSubtype[Array[Byte], DescribedAs[Not[Empty], "Token hash must be a non-empty array of bytes."]]:
    def of(jwt: JwtToken): TokenHash =
      TokenHash.assume(MessageDigest.getInstance("SHA-256").digest(jwt.value.getBytes(UTF_8)))

  final case class Data(tokenHash: TokenHash, userId: User.ID, expiresAt: ZonedDateTime) extends AuthSession:
    override protected type thisType = Data
  object Data:
    given Show[Data] = d => s"userId = ${d.userId} | expiresAt = ${d.expiresAt}"

  final case class Existing(createdAt: ZonedDateTime, data: Data) extends AuthSession:
    override protected type thisType = Existing

    def tokenHash: TokenHash = data.tokenHash

    def userId: User.ID = data.userId

    def expiresAt: ZonedDateTime = data.expiresAt

  object Existing:
    given Show[Existing] = e => s"created_at = ${e.createdAt} | ${e.data.show}"
