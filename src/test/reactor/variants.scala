package tests.reactor

import cats.effect.unsafe.implicits.global

import scala_bot.reactor.Reactor
import scala_bot.basics._
import scala_bot.test.{hasInfs, hasStatus, Player, preClue, setup, takeTurn, TestVariant}, Player._

import scala_bot.utils.pipe
import scala_bot.logger.{Logger, LogLevel}

class Variants extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("it understands a playable pink promise"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "r1", "r4", "y4", "y4"),
			Vector("g4", "g1", "g4", "b4", "b4")
		),
			playStacks = Some(Vector(1, 2, 1, 1, 2)),
			variant = TestVariant.Pink5,
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 2 to Alice (slots 2,4)"))

		// Alice should play slot 2.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Play(game.state.hands(Alice.ordinal)(1)))
		hasInfs(game, None, Alice, 2, Vector("r2", "g2", "b2"))

		// Alice's slot 4 is not playable.
		val playables = game.common.obviousPlayables(game, Alice.ordinal)
		assert(playables.length == 1 && playables(0) == game.state.hands(Alice.ordinal)(1))

	test("it tries to follow pink promise"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("i5", "i2", "g3", "g3", "r3"),
			Vector("r4", "r4", "y4", "y4", "b4")
		),
			variant = TestVariant.Pink5,
			starting = Alice
		)

		// Alice should clue 2 to Bob, not 5 (or 1, 3 or 4).
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Rank(Bob.ordinal, 2))

	test("it understands a brown tcm"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "r1", "r4", "y4", "y4"),
			Vector("g4", "g1", "g4", "b4", "b4")
		),
			playStacks = Some(Vector(1, 2, 1, 1, 2)),
			variant = TestVariant.Brown5,
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 1 to Alice (slots 2,4)"))

		// Alice does not have a playable.
		assert(game.common.obviousPlayables(game, Alice.ordinal).isEmpty)
		hasStatus(game, Alice, 1, CardStatus.None)

	test("it doesn't brown tcm when it can't be saving a brown on chop"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "r1", "r4", "y4", "y4"),
			Vector("g4", "g1", "g4", "b4", "b4")
		),
			playStacks = Some(Vector(1, 2, 1, 1, 2)),
			variant = TestVariant.Brown5,
			init = preClue(Alice, 5, Seq("1")),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 1 to Alice (slots 2,4)"))

		// Since Alice had a safe action, this is a trash push.
		assertEquals(game.common.obviousPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(0)))
		hasStatus(game, Alice, 1, CardStatus.DragToPlay)

	test("understands a brown tempo clue"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("y2", "r2", "g4", "b4", "n4"),
			Vector("r4", "y4", "g4", "b4", "n4"),
		),
			starting = Cathy,
			variant = TestVariant.Brown5,
			clueTokens = 4,
			init =
				preClue[Reactor](Alice, 2, Seq("brown")) andThen
				preClue[Reactor](Alice, 4, Seq("brown"))
		)
		.pipe(takeTurn("Cathy clues brown to Alice (slots 2,4)"))

		// This is a tempo clue on slot 4.
		assertEquals(game.common.obviousPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(3)))
		hasStatus(game, Alice, 4, CardStatus.CalledToPlay)

	test("it uses value cluing for pink"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "r1", "r4", "y4", "y4"),
			Vector("g4", "r4", "g4", "b4", "b4")
		),
			variant = TestVariant.Pink5,
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 4 to Bob"))

		// 3 + 1 = 4, not 2 + 1 = 3
		hasStatus(game, Alice, 3, CardStatus.DragToPlay)

	test("understands a pink tempo clue"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("y2", "r2", "g4", "b4", "i4"),
			Vector("r4", "y4", "g4", "b4", "i4"),
		),
			starting = Cathy,
			variant = TestVariant.Pink5,
			clueTokens = 4,
			init =
				preClue[Reactor](Alice, 2, Seq("pink")) andThen
				preClue[Reactor](Alice, 4, Seq("pink"))
		)
		.pipe(takeTurn("Cathy clues 4 to Alice (slots 2,4)"))

		// This is a tempo clue on slot 4.
		assertEquals(game.common.obviousPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(3)))
		hasStatus(game, Alice, 4, CardStatus.CalledToPlay)

	test("it uses value cluing for rainbow"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g1", "b1", "r4", "r4", "y4"),
			Vector("g4", "y4", "g4", "b4", "b4")
		),
			variant = TestVariant.Rainbow5,
			starting = Cathy,
			clueTokens = 6
		)
		.pipe(takeTurn("Cathy clues red to Bob"))

		// 5 + 1 = 1, not 2 + 1 = 3
		hasStatus(game, Alice, 5, CardStatus.CalledToDiscard)
