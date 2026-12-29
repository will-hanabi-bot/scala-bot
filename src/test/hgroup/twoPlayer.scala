package tests.hgroup

import cats.effect.unsafe.implicits.global

import scala_bot.basics._
import scala_bot.test.{Colour, hasInfs, hasStatus, Player, preClue, setup, takeTurn, TestVariant}, Player._
import scala_bot.hgroup.HGroup

import scala_bot.utils.{pipe, tap}
import scala_bot.logger.{Logger, LogLevel}

class TwoPlayer extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("gives a double save"):
		val game = setup(HGroup.atLevel(1), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g4", "r1", "b3", "b2", "y5")
		),
			clueTokens = 4,
			init = preClue(Bob, 2, Seq("1"))
		)

		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Rank(Bob.ordinal, 5))

	test("understands a fill-in bluff"):
		val game = setup(HGroup.atLevel(11, mode2p = true), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("y1", "r3", "b4", "b4", "p4")
		),
			clueTokens = 4,
			init = preClue(Bob, 2, Seq("3"))
		)
		.pipe(takeTurn("Alice clues red to Bob"))
		.tap: g =>
			hasStatus(g, Bob, 1, CardStatus.Bluffed)
		.pipe(takeTurn("Bob plays y1", "y4"))

		hasStatus(game, Bob, 3, CardStatus.None)

	test("receives a fill-in bluff with colour"):
		val game = setup(HGroup.atLevel(11, mode2p = true), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "r4", "b4", "b4", "p4")
		),
			starting = Bob,
			clueTokens = 4,
			init = preClue(Alice, 2, Seq("3"))
		)
		.pipe(takeTurn("Bob clues red to Alice (slot 2)"))
		.tap: g =>
			hasStatus(g, Alice, 1, CardStatus.Bluffed)
		.pipe(takeTurn("Alice plays y1 (slot 1)"))

		hasStatus(game, Alice, 3, CardStatus.None)

	test("receives a fill-in bluff with rank"):
		val game = setup(HGroup.atLevel(11, mode2p = true), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("y4", "y4", "b4", "b4", "p4")
		),
			starting = Bob,
			clueTokens = 4,
			init = preClue(Alice, 2, Seq("red"))
		)
		.pipe(takeTurn("Bob clues 4 to Alice (slot 2)"))
		.tap: g =>
			hasStatus(g, Alice, 1, CardStatus.Bluffed)
		.pipe(takeTurn("Alice plays r1 (slot 1)"))

		hasStatus(game, Alice, 3, CardStatus.None)

	test("receives a flush clue"):
		val game = setup(HGroup.atLevel(1, mode2p = true), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("y4", "y4", "b4", "b4", "p4")
		),
			starting = Bob,
			clueTokens = 4,
			discarded = Vector("r4"),
			init =
				preClue[HGroup](Alice, 2, Seq("5")) andThen
				preClue[HGroup](Alice, 3, Seq("5")) andThen
				preClue[HGroup](Alice, 4, Seq("5")) andThen
				preClue[HGroup](Alice, 5, Seq("5"))
		)
		.pipe(takeTurn("Bob clues red to Alice (slots 1,3)"))

		// Slot 1 is exactly r1, not [r1,r4].
		hasInfs(game, None, Alice, 1, Vector("r1"))

	test("gives a flush clue play"):
		val game = setup(HGroup.atLevel(1, mode2p = true), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b5", "p5")
		),
			clueTokens = 4,
			playStacks = Some(Vector(2, 0, 0, 0, 0)),
			discarded = Vector("r4", "p3"),
			init =
				preClue[HGroup](Bob, 2, Seq("yellow")) andThen
				preClue[HGroup](Bob, 3, Seq("green")) andThen
				preClue[HGroup](Bob, 4, Seq("5")) andThen
				preClue[HGroup](Bob, 5, Seq("5"))
		)

		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Colour(Bob.ordinal, Colour.Red.ordinal))

	test("gives a flush clue save in black"):
		val game = setup(HGroup.atLevel(1, mode2p = true), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("k3", "y5", "g5", "b5", "r5")
		),
			clueTokens = 4,
			variant = TestVariant.Black5,
			init =
				preClue[HGroup](Bob, 2, Seq("5")) andThen
				preClue[HGroup](Bob, 3, Seq("5")) andThen
				preClue[HGroup](Bob, 4, Seq("5")) andThen
				preClue[HGroup](Bob, 5, Seq("5"))
		)

		// Even though it's k3, Alice should clue 3 instead of black.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Rank(Bob.ordinal, 3))

	test("receives a tempo reveal over a tempo + play"):
		val game = setup(HGroup.atLevel(1, mode2p = true), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b5", "p5")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 0, 0, 0, 0)),
			init =
				preClue[HGroup](Alice, 2, Seq("2"))
		)
		.pipe(takeTurn("Bob clues 2 to Alice (slot 5)"))
		.pipe(takeTurn("Alice bombs r4 (slot 1)"))			// so new slot 1 doesn't have !2
		.pipe(takeTurn("Bob clues red to Alice (slots 1,5)"))

		// Slot 1 can be any useful red card.
		assert(game.common.thoughts(game.state.hands(Alice.ordinal)(0)).inferred.length > 1)

	test("doesn't receive a tempo reveal when it was already playing"):
		val game = setup(HGroup.atLevel(1, mode2p = true), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b5", "p5")
		),
			starting = Bob,
			init =
				preClue[HGroup](Alice, 2, Seq("2"))
		)
		.pipe(takeTurn("Bob clues 1 to Alice (slot 5)"))
		.pipe(takeTurn("Alice bombs r4 (slot 1)"))			// so new slot 1 doesn't have !2
		.pipe(takeTurn("Bob clues red to Alice (slots 1,5)"))

		// Slot 1 is exactly r2.
		hasInfs(game, None, Alice, 1, Vector("r2"))
