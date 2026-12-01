package io.tyoras.cards.server.endpoints.games.ers

import cats.data.NonEmptyList
import cats.effect.{IO, Resource}
import io.tyoras.cards.domain.game.ers.EgyptianRatscrew
import io.tyoras.cards.domain.game.ers.codecs.given
import io.tyoras.cards.domain.game.ers.model.ERsGameState
import io.tyoras.cards.domain.game.{Game, GameService, GameTyp}
import io.tyoras.cards.domain.user.UserService
import io.tyoras.cards.domain.user.model.User
import io.tyoras.cards.server.endpoints.Endpoint
import io.tyoras.cards.server.endpoints.games.GameTypeEndpointSpec
import io.tyoras.cards.server.protocol.chat.ChatProtocol
import io.tyoras.cards.server.protocol.fixtures.*
import io.tyoras.cards.server.protocol.game.GameProtocol
import io.tyoras.cards.shared.endpoint.ErrorPayloads.Response.ApiMessage
import io.tyoras.cards.shared.endpoint.games.Payloads
import io.tyoras.cards.shared.endpoint.games.ers.Payloads.Request.Creation
import org.http4s.circe.CirceEntityCodec.*
import io.circe.Json
import org.http4s.Status
import sttp.model.Method.{GET, POST}

import java.util.UUID

class ERsEndpointSpec extends GameTypeEndpointSpec:
  override protected def makeEndpoint(
      games: GameService[IO],
      users: UserService[IO],
      protocol: GameProtocol[IO],
      chat: ChatProtocol[IO]
  ): Resource[IO, Endpoint[IO]] = ERsEndpoint.make[IO](games, users, protocol, chat)

  /** Register an active Egyptian Ratscrew game between the given players */
  override protected def registerGame(e: Env, p1: User.ID, p2: User.ID): IO[Game.ID] =
    val gameId = newGameId
    val state  = ERsGameState.Init(ersTwoPlayersContext(p1, p2))
    for
      _   <- e.games.update(ersGame(gameId, state))
      ers <- EgyptianRatscrew.fromState[IO](gameId, state)
      _   <- e.protocol.registerActiveGame(gameId, ers)
    yield gameId

  path(path = "/api/games/ers")(
    supports(
      POST,
      pathParameters = (),
      description = "Create a new Egyptian Ratscrew game",
      summary = "Create a new Egyptian Ratscrew game",
      securitySchemes = Seq(bearerScheme),
      tags = Seq("games", "ers")
    )(
      onRequest(body = Creation(NonEmptyList.of(creator.id, other.id)))
        .respondsWith[Payloads.Response.Game](Status.Created, description = "Return the created game")
        .assert { ctx =>
          withEnv { e =>
            val response = ctx.performRequest(e.routes)

            response.status.code shouldBe Status.Created.code
            val game = response.body
            game.gameType shouldBe GameTyp.EgyptianRatscrew
            game.players shouldBe NonEmptyList.of(creator.id, other.id)

            val stored = e.games.readById[ERsGameState](game.id).unsafeRunSync()
            stored.map(_.data.createdBy) shouldBe Some(creator.id)
            stored.map(_.state) match
              case Some(init: ERsGameState.Init) =>
                init.ready shouldBe empty
                init.context.players.keySet shouldBe Set(creator.id, other.id)
              case s => fail(s"Expected a stored Init state but got $s")

            e.protocol.activeGames.unsafeRunSync().get(game.id, GameTyp.EgyptianRatscrew) shouldBe defined
          }
        },
      onRequest(body = Creation(NonEmptyList.of(creator.id, newUserId)))
        .respondsWith[ApiMessage](Status.BadRequest, description = "Return 400 when some players are unknown")
        .assert { ctx =>
          withEnv { e =>
            val response = ctx.performRequest(e.routes)

            response.status.code shouldBe Status.BadRequest.code
            response.body.code shouldBe "invalid_request"
            e.games.store.get.unsafeRunSync() shouldBe empty
          }
        },
      onRequest(body = Json.obj("players" -> Json.arr()))
        .respondsWith[ApiMessage](Status.UnprocessableContent, description = "Return 422 when the payload can't be decoded")
        .assert { ctx =>
          withEnv { e =>
            val response = ctx.performRequest(e.routes)

            response.status.code shouldBe Status.UnprocessableContent.code
            response.body.code shouldBe "validation_error"
            all(response.body.errors.map(_.field)) should startWith("players")
            e.games.store.get.unsafeRunSync() shouldBe empty
          }
        },
      onRequest(body = Creation(NonEmptyList.of(creator.id, other.id)), security = invalidToken)
        .respondsWith[AuthFailure](Status.Forbidden, description = "Return 403 when the auth token is invalid")
        .assert { ctx =>
          withEnv { e =>
            ctx.performRequest(e.routes).status.code shouldBe Status.Forbidden.code
            e.games.store.get.unsafeRunSync() shouldBe empty
          }
        },
      onRequest(body = Creation(NonEmptyList.of(creator.id, other.id)), security = expiredToken)
        .respondsWith[AuthFailure](Status.Forbidden, description = "Return 403 when the auth token is expired")
        .assert { ctx =>
          withEnv { e =>
            ctx.performRequest(e.routes).status.code shouldBe Status.Forbidden.code
            e.games.store.get.unsafeRunSync() shouldBe empty
          }
        }
    )
  )

  path(path = "/api/games/ers/active")(
    supports(
      GET,
      pathParameters = (),
      description = "List the active Egyptian Ratscrew games of the authenticated player",
      summary = "List the player active Egyptian Ratscrew games",
      securitySchemes = Seq(bearerScheme),
      tags = Seq("games", "ers")
    )(
      onRequest().respondsWith[List[UUID]](Status.Ok, description = "Return the IDs of the player active games").assert { ctx =>
        withEnv { e =>
          val playerGame = registerGame(e, creator.id, other.id).unsafeRunSync()
          registerGame(e, other.id, third.id).unsafeRunSync() // not involving the player, must not be listed

          val response = ctx.performRequest(e.routes)

          response.status.code shouldBe Status.Ok.code
          response.body shouldBe List(playerGame.unwrap)
        }
      },
      onRequest(security = invalidToken).respondsWith[AuthFailure](Status.Forbidden, description = "Return 403 when the auth token is invalid").assert { ctx =>
        withEnv { e =>
          ctx.performRequest(e.routes).status.code shouldBe Status.Forbidden.code
        }
      },
      onRequest(security = expiredToken).respondsWith[AuthFailure](Status.Forbidden, description = "Return 403 when the auth token is expired").assert { ctx =>
        withEnv { e =>
          ctx.performRequest(e.routes).status.code shouldBe Status.Forbidden.code
        }
      }
    )
  )
