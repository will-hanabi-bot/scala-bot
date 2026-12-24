package tests.hgroup.level9

import cats.effect.unsafe.implicits.global

import scala_bot.basics._
import scala_bot.test.{Colour, fullyKnown, hasInfs, hasStatus, Player, preClue, setup, takeTurn, TestVariant}, Player._
import scala_bot.hgroup.{HGroup, StallInterp}

import scala_bot.utils.{pipe, tap}
import scala_bot.logger.{Logger, LogLevel}

class Stalling extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("doesn't dda stall before level 9"):
		val game = setup(HGroup.atLevel(8), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r5", "g4", "b4", "b3", "g3"),
			Vector("y4", "y4", "r4", "r3", "p3")
		),
			starting = Cathy,
			clueTokens = 4
		)
		.pipe(takeTurn("Cathy discards p3", "g2"))
		.pipe(takeTurn("Alice clues 5 to Bob"))

		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("doesn't dda stall in 2p"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r5", "g4", "b4", "b3", "g3")
		),
			starting = Bob,
			clueTokens = 4
		)
		.pipe(takeTurn("Bob discards g3", "p3"))
		.pipe(takeTurn("Alice clues 5 to Bob"))

		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("understands a locked hand stall"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b4", "g4", "b4", "b3"),
			Vector("y4", "y4", "r4", "r3"),
			Vector("y5", "r5", "b5", "g5")
		),
			starting = Cathy,
			discarded = Vector("p4")
		)
		.pipe(takeTurn("Cathy clues 5 to Donald"))
		.pipe(takeTurn("Donald clues purple to Alice (slot 4)"))

		hasInfs(game, None, Alice, 4, Vector("p1", "p2", "p3", "p4", "p5"))

	test("understands a fill-in stall on cm'd cards"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b4", "g4", "b4", "b3"),
			Vector("y4", "y4", "r4", "r3"),
			Vector("y5", "r5", "b5", "g5")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 1, 1, 1, 1))
		)
		.pipe(takeTurn("Bob clues 1 to Alice (slot 2)"))
		.pipe(takeTurn("Cathy clues 5 to Donald"))
		.pipe(takeTurn("Donald clues purple to Alice (slot 3)"))

		assertEquals(game.lastMove, Some(ClueInterp.Stall))
		hasInfs(game, None, Alice, 3, Vector("p2", "p3", "p4", "p5"))

	test("understands a save can look like a stall"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b4", "g4", "b4", "b3"),
			Vector("y4", "y4", "r4", "r3"),
			Vector("y5", "r5", "b5", "g5")
		),
			starting = Cathy,
			discarded = Vector("b3")
		)
		.pipe(takeTurn("Cathy clues 5 to Donald"))
		.pipe(takeTurn("Donald clues 3 to Bob"))

		hasInfs(game, None, Bob, 4, Vector("r3", "y3", "g3", "b3", "p3"))

	test("doesn't interpret a stall when a play clue is available"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b1", "g4", "b4", "b3"),
			Vector("y4", "y4", "r4", "r3"),
			Vector("y5", "r5", "b5", "g5")
		),
			starting = Cathy,
		)
		.pipe(takeTurn("Cathy clues 5 to Donald"))
		.pipe(takeTurn("Donald clues purple to Alice (slot 4)"))

		// Can't be LHS, since b1 is available.
		hasInfs(game, None, Alice, 4, Vector("p1"))

	test("doesn't interpret a stall when a save clue is available"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("y3", "g4", "b3", "b4"),
			Vector("y4", "y4", "r4", "r3"),
			Vector("y5", "r5", "b5", "g5")
		),
			starting = Cathy,
			discarded = Vector("b4", "p4")
		)
		.pipe(takeTurn("Cathy clues 5 to Donald"))
		.pipe(takeTurn("Donald clues purple to Alice (slot 4)"))

		// Can't be LHS, since b4 is available.
		hasInfs(game, None, Alice, 4, Vector("p1", "p4"))

	test("doesn't interpret a stall when loaded"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b3", "r2", "b4", "g4"),
			Vector("y4", "y4", "r4", "r3"),
			Vector("y5", "r5", "b5", "g5")
		),
			starting = Bob,
			playStacks = Some(Vector(4, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Bob clues 5 to Donald"))
		.pipe(takeTurn("Cathy clues red to Donald"))
		.pipe(takeTurn("Donald clues green to Alice (slot 4)"))

		// Can't be LHS, since Donald can play r5.
		hasInfs(game, None, Alice, 4, Vector("g1"))

	test("interprets a stall when the giver thinks it's a stall"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b3", "p4"),
			Vector("r4", "y4", "g4", "b4", "p4")
		),
			starting = Bob,
			clueTokens = 5
		)
		.pipe(takeTurn("Bob discards p4", "r5"))
		.pipe(takeTurn("Cathy clues 5 to Bob"))

		assertEquals(game.lastMove, Some(ClueInterp.Stall))

	test("doesn't give a LHS when a 5 Stall is available, even in early game after a 5 Stall"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r4", "y5", "g4", "b4"),
			Vector("r5", "r1", "g3", "b3")
		),
			playStacks = Some(Vector(2, 0, 0, 0, 0)),
			discarded = Vector("y4", "p4")
		)
		.pipe(takeTurn("Alice clues 5 to Bob"))		// 5 Stall
		.pipe(takeTurn("Bob clues 4 to Alice (slots 3,4)"))
		.pipe(takeTurn("Cathy clues 5 to Alice (slots 1,2)"))

		// Alice must clue 5 to Cathy (as opposed to something like LHS with 3 to Cathy).
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Rank(Cathy.ordinal, 5))

	test("interprets a finesse when a play clue is available"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b1", "g4", "b4", "g2"),
			Vector("y4", "y4", "r4", "r3"),
			Vector("y5", "r5", "b5", "g5")
		),
			starting = Cathy,
		)
		.pipe(takeTurn("Cathy clues 5 to Donald"))
		.pipe(takeTurn("Donald clues green to Bob (slot 4)"))

		// Can't be LHS, since b1 is available.
		hasInfs(game, None, Alice, 1, Vector("g1"))
		hasStatus(game, Alice, 1, CardStatus.Finessed)

	test("interprets a finesse when a fill-in is available"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b3", "g4", "g2", "b4"),
			Vector("y4", "y4", "r5", "r4"),
			Vector("r2", "y2", "b5", "g5")
		),
			playStacks = Some(Vector(2, 0, 0, 0, 2)),
			discarded = Vector("r4")
		)
		.pipe(takeTurn("Alice clues 5 to Donald"))
		.pipe(takeTurn("Bob clues red to Cathy"))	// r4 save
		.pipe(takeTurn("Cathy clues 2 to Donald"))
		.pipe(takeTurn("Donald clues red to Cathy"))

		// Can't be a Hard Burn, since filling r5 is available.
		hasInfs(game, None, Alice, 1, Vector("r3"))
		hasStatus(game, Alice, 1, CardStatus.Finessed)

	test("understands a tempo clue when there are better clues available"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b3", "r1", "g2", "b4", "p4"),
			Vector("y4", "y4", "r3", "y2", "g4")
		),
			starting = Cathy,
			playStacks = Some(Vector(2, 0, 0, 0, 0)),
			discarded = Vector("p4"),
			clueTokens = 6,
			init = (game) =>
				preClue[HGroup](Cathy, 3, Seq("red"))(game)
					.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Cathy discards g4", "p2"))		// g4 dda
		.pipe(takeTurn("Alice clues red to Cathy"))		// p4 save to Bob, y2 save to Cathy

		// Cathy's red card should be known r3, and y2 should be chop moved from TCCM.
		hasInfs(game, None, Cathy, 4, Vector("r3"))
		hasStatus(game, Cathy, 5, CardStatus.ChopMoved)

	test("understands a tempo clue stall"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b3", "r1", "g2", "b4", "g3"),
			Vector("y4", "y4", "r3", "p4", "g4")
		),
			starting = Cathy,
			playStacks = Some(Vector(2, 0, 0, 0, 0)),
			clueTokens = 6,
			init = (game) =>
				preClue[HGroup](Cathy, 3, Seq("red"))(game)
					.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Cathy discards g4", "p4"))
		.pipe(takeTurn("Alice clues 3 to Cathy"))		// nothing to clue

		// Cathy's red card should be known r3, and p4 shouldn't be chop moved.
		hasInfs(game, None, Cathy, 4, Vector("r3"))
		hasStatus(game, Cathy, 5, CardStatus.None)

	test("finds all clues in a locked hand situation"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "r4", "b2", "b2", "r1"),
			Vector("y4", "y4", "r4", "r3", "g2")
		))
		.pipe(takeTurn("Alice clues 2 to Cathy"))
		.pipe(takeTurn("Bob clues 5 to Alice (slots 1,2,3,4,5)"))
		.pipe(takeTurn("Cathy clues red to Bob"))

		val fillIn1 = takeTurn("Alice clues 3 to Bob")(game)
		assertEquals(fillIn1.lastMove, Some(ClueInterp.Stall))
		assertEquals(fillIn1.stallInterp, Some(StallInterp.FillIn))

		val fillIn2 = takeTurn("Alice clues 4 to Bob")(game)
		assertEquals(fillIn2.lastMove, Some(ClueInterp.Stall))
		assertEquals(fillIn2.stallInterp, Some(StallInterp.FillIn))

		val lhs = takeTurn("Alice clues 3 to Cathy")(game)
		assertEquals(lhs.lastMove, Some(ClueInterp.Stall))
		assertEquals(lhs.stallInterp, Some(StallInterp.Locked))

		// 2 to Cathy is not a valid Hard Burn.
		val illegal = takeTurn("Alice clues 2 to Cathy")(game)
		assertEquals(illegal.lastMove, Some(ClueInterp.Mistake))

	test("gives a bad touch save in stalling situations"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r1", "r4", "b3", "r2", "p2"),
			Vector("y5", "y4", "r4", "g2", "g4")
		),
			starting = Bob,
			playStacks = Some(Vector(2, 2, 2, 0, 0)),
			clueTokens = 4
		)
		.pipe(takeTurn("Bob clues 5 to Cathy"))
		.pipe(takeTurn("Cathy discards g4", "p4"))

		// Alice is in DDA, she should clue 2 to Bob even though it bad touches.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Rank(Bob.ordinal, 2))

	test("5 stalls to the one closest to chop"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r2", "y4", "r5", "g2", "r3"),
			Vector("y5", "r4", "b3", "b4", "b1")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues blue to Cathy"))
		.pipe(takeTurn("Cathy clues 5 to Alice (slot 5)"))

		// Alice should 5 Stall on Cathy, since Bob's 5 is farther away from chop.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Rank(Cathy.ordinal, 5))

	test("respects FPE for 5 stalls"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r1", "y4", "r5", "g2", "r3"),
			Vector("y5", "r4", "b3", "b4", "b1")
		),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 5 to Alice (slot 3)"))

		assertEquals(game.lastMove, Some(ClueInterp.Stall))

	test("doesn't use FPE to end early game"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r1", "y4", "g4", "b4", "p4"),
			Vector("r4", "y4", "g4", "b4", "p4")
		),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 5 to Alice (slot 5)"))

		assert(game.earlyGameClue(Alice.ordinal).nonEmpty)

	test("considers an FPE"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "y4", "g5", "b4", "p3"),
			Vector("r1", "y4", "g4", "b4", "p4")
		),
			clueTokens = 5
		)

		// 5 Stalling saves p3 for 1 round.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Rank(Bob.ordinal, 5))

	test("doesn't consider FPE when there is a save clue"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "y4", "g5", "b4", "p3"),
			Vector("r1", "y4", "g4", "b4", "p5")
		),
			clueTokens = 5
		)
		.pipe(takeTurn("Alice clues 5 to Bob"))

		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("allows a 5 Stall FPE outside of early game"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("y5", "r5", "b5", "g5"),
			Vector("y4", "p5", "r4", "r3"),
			Vector("b1", "g4", "b4", "b3")
		),
			init = _.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Alice clues 5 to Bob"))

		val fpe = takeTurn("Bob clues 5 to Cathy")(game)
		assertEquals(fpe.lastMove, Some(ClueInterp.Stall))

		// But doesn't allow a locked hand stall
		val finesse = takeTurn("Bob clues red to Cathy")(game)
		assertEquals(finesse.lastMove, Some(ClueInterp.Play))

	test("discards in early game instead of leaving a locked next player at 0 clues"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r5", "r2", "y5", "b2"),
			Vector("g4", "p3", "r4", "b4"),
			Vector("g2", "p5", "b3", "g4")
		),
			playStacks = Some(Vector(0, 0, 1, 0, 0)),
			clueTokens = 1,
			init =
				preClue[HGroup](Bob, 1, Seq("5")) andThen
				preClue[HGroup](Bob, 2, Seq("2")) andThen
				preClue[HGroup](Bob, 3, Seq("5")) andThen
				preClue[HGroup](Bob, 4, Seq("2")) andThen
				preClue[HGroup](Donald, 2, Seq("purple"))
		)

		assert(game.inEarlyGame)
		assert(game.earlyGameClue(Alice.ordinal).isDefined)
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Discard(game.state.hands(Alice.ordinal)(3)))

	// Removed -- No play clues with 5
	// test("respects potentially having a clue in their hand when interpreting a stall"):
	// 	val game = setup(HGroup.atLevel(9), Vector(
	// 		Vector("xx", "xx", "xx", "xx", "xx"),
	// 		Vector("r1", "y4", "y1", "g4", "p4"),
	// 		Vector("r3", "r4", "r4", "p1", "b4")
	// 	),
	// 		starting = Bob,
	// 		playStacks = Some(Vector(2, 3, 0, 0, 0)),
	// 		discarded = Vector("r3")
	// 	)
	// 	.pipe(takeTurn("Bob clues 5 to Alice (slots 2,3)"))	// r5 finesse (Cathy), y5 finesse (self)

	// 	// We can see a clue to Cathy, so it can't be a 5 Stall.

	// 	val redFinesse = takeTurn("Cathy plays r3", "r1")(game)
	// 	hasInfs(redFinesse, None, Alice, 2, Vector("r5"))

	// 	val yellowFinesse = takeTurn("Cathy discards b4", "r1")(game)
	// 	hasInfs(yellowFinesse, None, Alice, 2, Vector("y5"))
	// 	hasStatus(yellowFinesse, Alice, 1, CardStatus.Finessed)

	test("gives a play clue in a stalling situation, even when it looks like a save"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b3", "m4"),
			Vector("r4", "y4", "g4", "m4", "b3")
		),
			starting = Cathy,
			playStacks = Some(Vector(0, 0, 0, 2, 0)),
			discarded = Vector("m3"),
			variant = TestVariant.Rainbow5,
			init = preClue(Bob, 5, Vector("red"))
		)
		.pipe(takeTurn("Cathy clues 5 to Alice (slots 1,2,3,4,5)"))

		// Alice must clue Cathy's b3, even though it gets 0 playables.
		assert(game.takeAction.unsafeRunSync() match
			case PerformAction.Rank(target, value) => target == Cathy.ordinal && value == 3
			case PerformAction.Colour(target, value) => target == Cathy.ordinal && value == 3
			case _ => false
		)

		// Alice is not allowed to give a Fill-In Stall.
		val mistakeGame = takeTurn("Alice clues 4 to Bob")(game)
		assertEquals(mistakeGame.lastMove, Some(ClueInterp.Mistake))

		val stallGame = takeTurn("Alice clues 3 to Cathy")(game)
		assertEquals(stallGame.lastMove, Some(ClueInterp.PlayLooksSave))

	test("ends early game when an unclued chop-moved card is discarded"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("p5", "y4", "g4", "r1", "b3"),
			Vector("r2", "y4", "g4", "b4", "p4")
		),
			playStacks = Some(Vector(1, 1, 1, 1, 1)),
			clueTokens = 4,
			init = preClue(Cathy, 1, Vector("red"))
		)
		.pipe(takeTurn("Alice clues 1 to Bob"))				// TCM on b3
		.tap: g =>
			hasStatus(g, Bob, 5, CardStatus.ChopMoved)
			assertEquals(g.inEarlyGame, true)
		.pipe(takeTurn("Bob discards b3", "y3"))			// discards unclued CM'd card
		.tap: g =>
			assertEquals(g.inEarlyGame, false)
		.pipe(takeTurn("Cathy plays r2", "p3"))				// clears DDA

		// Early game has ended, so Alice should discard chop instead of 5 stalling Bob's p5.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Discard(game.state.hands(Alice.ordinal)(4)))
		assertEquals(takeTurn("Alice clues 5 to Bob")(game).lastMove, Some(ClueInterp.Mistake))

class DoubleDiscardAvoidance extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("will give a 5 stall in dda"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r2", "y5", "b2", "g4"),
			Vector("b3", "p4", "b4", "b2"),
			Vector("y4", "b4", "r4", "r3")
		),
			starting = Donald,
			clueTokens = 0
		)
		.pipe(takeTurn("Donald discards r3", "p3"))
		.tap: g =>
			assertEquals(g.takeAction.unsafeRunSync(), PerformAction.Rank(Bob.ordinal, 5))
		.pipe(takeTurn("Alice clues 5 to Bob"))

		assertEquals(game.lastMove, Some(ClueInterp.Stall))

	test("will discard in dda if the copy is visible"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r3", "y5", "b2", "g4"),
			Vector("b3", "p4", "b4", "b2"),
			Vector("y4", "b4", "r4", "r3")
		),
			starting = Donald,
			clueTokens = 0
		)
		.pipe(takeTurn("Donald discards r3", "p3"))
		.tap: g =>
			// Since Alice can see the other copy of r3, she should discard.
			assertEquals(g.takeAction.unsafeRunSync(), PerformAction.Discard(g.state.hands(Alice.ordinal)(3)))
		.pipe(takeTurn("Alice clues 5 to Bob"))

		// Alice can't stall when not in DDA.
		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("will discard in dda if a clue is needed for locked player"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r5", "y5", "g5", "b5"),
			Vector("y1", "r1", "r1", "r2"),
			Vector("y1", "g1", "g1", "r3")
		),
			playStacks = Some(Vector(1, 1, 1, 1, 1)),
			starting = Cathy,
			clueTokens = 1
		)
		.pipe(takeTurn("Cathy clues 5 to Bob"))
		.pipe(takeTurn("Donald discards r3", "b3"))

		// Alice is technically in DDA, but if Alice discards
		// Bob won't have a clue and will for sure have to discard a critical.
		// Assume that Cathy knew this line was safe and discard.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Discard(game.state.hands(Alice.ordinal)(3)))

	test("doesn't trigger dda from a sarcastic discard"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r3", "y5", "b2", "g4"),
			Vector("b3", "b1", "g1", "b3"),
			Vector("b1", "b4", "r4", "r3")
		),
			starting = Bob,
			discarded = Vector("b1"),
			clueTokens = 2
		)
		.pipe(takeTurn("Bob clues 1 to Cathy"))
		.pipe(takeTurn("Cathy clues blue to Donald"))
		.pipe(takeTurn("Donald discards b1", "p3"))

		assertEquals(game.dda, None)

	test("doesn't try to finesse a player who assumes dda"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r1", "y4", "g4", "b4", "p4"),
			Vector("r2", "y4", "g4", "b4", "p4")
		),
			starting = Cathy,
			clueTokens = 0,
			init = preClue(Cathy, 1, Seq("2"))
		)
		.pipe(takeTurn("Cathy discards p4", "p3"))
		.pipe(takeTurn("Alice clues red to Cathy"))

		// Bob will think this is a fill-in stall, so it won't work.
		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("finesses a player who knows it's not dda"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r1", "y4", "g4", "b4", "b4"),
			Vector("r2", "y4", "g4", "p4", "p4")
		),
			starting = Cathy,
			clueTokens = 0,
			init = preClue(Cathy, 1, Seq("2"))
		)
		.pipe(takeTurn("Cathy discards p4 (slot 5)", "p3"))
		.pipe(takeTurn("Alice clues red to Cathy"))

		// Bob knows we aren't in DDA, so he will react.
		hasStatus(game, Bob, 1, CardStatus.Finessed)
		assertEquals(game.lastMove, Some(ClueInterp.Play))

	test("interprets an asymmetric 5cm"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "y4", "g4", "b4", "b4"),
			Vector("r4", "y4", "g4", "p4", "p4")
		),
			starting = Bob,
			clueTokens = 1
		)
		.pipe(takeTurn("Bob discards b4 (slot 5)", "p3"))
		.pipe(takeTurn("Cathy clues 5 to Alice (slot 4)"))

		// Because Cathy is not in DDA, we should discard slot 3.
		hasStatus(game, Alice, 5, CardStatus.ChopMoved)

	test("doesn't give a bad asymmetric 5cm"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "p4", "g4", "b5", "b4"),
			Vector("r4", "y4", "g4", "y4", "p4")
		),
			starting = Cathy,
			clueTokens = 1
		)
		.pipe(takeTurn("Cathy discards p4 (slot 5)", "p3"))
		.pipe(takeTurn("Alice clues 5 to Bob"))

		// Bob doesn't know that we aren't in DDA, so this 5cm doesn't work.
		hasStatus(game, Bob, 5, CardStatus.PermissionToDiscard)

class Anxiety extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("plays into anxiety"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("y5", "y2", "b4", "g4"),
			Vector("b1", "g4", "b4", "b2"),
			Vector("y4", "y4", "r4", "r3")
		),
			starting = Cathy,
			playStacks = Some(Vector(4, 0, 0, 0, 0)),
			clueTokens = 2
		)
		.pipe(takeTurn("Cathy clues 5 to Alice (slots 2,3,4)"))
		.pipe(takeTurn("Donald clues 2 to Alice (slot 1)"))

		// Alice should play slot 2 as r5.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Play(game.state.hands(Alice.ordinal)(1)))

	test("doesn't assume anxiety if there are clues available"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("y5", "y2", "b4", "g4"),
			Vector("b1", "g4", "b4", "b2"),
			Vector("y4", "y4", "r4", "r3")
		),
			starting = Donald,
			playStacks = Some(Vector(4, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Donald clues 5 to Alice (slots 1,2,3,4)"))

		// Alice should clue.
		val action = game.takeAction.unsafeRunSync()
		assert(action match
			case _: PerformAction.Rank => true
			case _: PerformAction.Colour => true
			case _ => false)

	test("doesn't play into impossible anxiety"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r5", "y2", "b4", "g4"),
			Vector("b1", "g4", "b4", "b2"),
			Vector("y4", "y4", "r4", "r3")
		),
			starting = Donald,
			playStacks = Some(Vector(4, 0, 0, 0, 0)),
			clueTokens = 1
		)
		.pipe(takeTurn("Donald clues 5 to Alice (slots 1,2,3,4)"))

		// Alice should discard, since it isn't possible to play any card.
		assert(game.takeAction.unsafeRunSync().isInstanceOf[PerformAction.Discard])

	test("forces the next player into anxiety by playing a connecting card"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r5", "y5", "b5", "g5"),
			Vector("b3", "g4", "b4", "b4"),
			Vector("y4", "y4", "r4", "r3")
		),
			starting = Cathy,
			playStacks = Some(Vector(3, 0, 0, 0, 0)),
			clueTokens = 2
		)
		.pipe(takeTurn("Cathy clues 5 to Bob"))
		.pipe(takeTurn("Donald clues red to Alice (slot 1)"))

		// Alice should play slot 1.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Play(game.state.hands(Alice.ordinal)(0)))

	test("forces the next player into anxiety by playing an unrelated card"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r5", "y5", "b5", "g5"),
			Vector("b3", "g4", "b4", "b4"),
			Vector("y4", "y4", "r4", "r3")
		),
			starting = Cathy,
			playStacks = Some(Vector(4, 0, 0, 0, 0)),
			clueTokens = 2
		)
		.pipe(takeTurn("Cathy clues 5 to Bob"))
		.pipe(takeTurn("Donald clues blue to Alice (slot 1)"))

		// Alice should play slot 1.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Play(game.state.hands(Alice.ordinal)(0)))

	test("gives an anxiety clue to the next player"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r3", "y5", "b5", "g5"),
			Vector("r1", "g4", "b4", "b4"),
			Vector("y4", "y4", "p4", "p3")
		),
			starting = Cathy,
			playStacks = Some(Vector(2, 0, 0, 0, 0)),
			discarded = Vector("r3", "r4", "b3"),
			clueTokens = 3,
			init = _.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Cathy clues 5 to Bob"))
		.pipe(takeTurn("Donald clues green to Alice (slot 1)"))

		// Alice should clue red/3 to Bob as anxiety
		val clues = Seq(PerformAction.Rank(Bob.ordinal, 3), PerformAction.Colour(Bob.ordinal, Colour.Red.ordinal))
		val action = game.takeAction.unsafeRunSync()
		assert(clues.contains(action), s"Expected clue, got ${action.fmt(game)}")

	test("doesn't give a lock clue that looks like anxiety"):
		val game = setup(HGroup.atLevel(9), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("y2", "y3", "b5", "p5", "g4"),
			Vector("y1", "g4", "p4", "r4", "r4")
		),
			starting = Cathy,
			playStacks = Some(Vector(1, 0, 0, 0, 0)),
			clueTokens = 2,
			init = fullyKnown(Bob, 5, "g4")
		)
		.pipe(takeTurn("Cathy clues 5 to Bob"))

		// Alice should clue 2 to Bob instead of 3, since Bob will suspect r3 and bomb slot 1 from anxiety.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Rank(Bob.ordinal, 2))
