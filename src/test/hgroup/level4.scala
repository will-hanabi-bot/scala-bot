package tests.hgroup.level4

import cats.effect.unsafe.implicits.global

import scala_bot.basics._
import scala_bot.test.{hasInfs, hasStatus, Player, preClue, setup, takeTurn, TestVariant}, Player._
import scala_bot.hgroup.HGroup

import scala_bot.utils.{pipe, tap}
import scala_bot.logger.{Logger, LogLevel}

class TrashCM extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("interprets a rank tcm for 1 card"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "r4", "b1", "r1", "b4")
		),
			playStacks = Some(Vector(2, 2, 2, 2, 2))
		)
		.pipe(takeTurn("Alice clues 1 to Bob"))

		assertEquals(game.lastMove, Some(ClueInterp.Discard))
		hasStatus(game, Bob, 5, CardStatus.ChopMoved)

	test("doesn't tcm if chop is trash"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "r4", "b1", "b4", "g2")
		),
			playStacks = Some(Vector(2, 2, 2, 2, 2))
		)
		.pipe(takeTurn("Alice clues 1 to Bob"))

		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("doesn't tcm if chop is duplicated"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "r4", "b1", "g4", "g4")
		),
			playStacks = Some(Vector(2, 2, 2, 2, 2))
		)
		.pipe(takeTurn("Alice clues 1 to Bob"))

		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("doesn't tcm if chop can be clued directly (critical)"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "r4", "b1", "r1", "g5")
		),
			playStacks = Some(Vector(2, 2, 2, 2, 2))
		)
		.pipe(takeTurn("Alice clues 1 to Bob"))

		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("doesn't tcm if chop can be clued directly (playable)"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "r4", "b1", "r1", "g3")
		),
			playStacks = Some(Vector(2, 2, 2, 2, 2))
		)
		.pipe(takeTurn("Alice clues 1 to Bob"))

		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("recognizes a delayed tcm on other"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "y4", "y1", "r3", "y3"),
			Vector("b4", "b4", "g4", "r1", "b3")
		),
			starting = Cathy,
			playStacks = Some(Vector(3, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Cathy clues red to Alice (slots 2,3)"))
		.pipe(takeTurn("Alice plays r4 (slot 2)"))
		.pipe(takeTurn("Bob clues red to Cathy"))

		hasStatus(game, Cathy, 5, CardStatus.ChopMoved)

	test("recognizes a delayed tcm on self"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b4", "g4", "r5", "r4"),
			Vector("g3", "y4", "y1", "y5", "b3"),
		),
			playStacks = Some(Vector(3, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues red to Bob"))
		.pipe(takeTurn("Bob plays r4", "g1"))
		.pipe(takeTurn("Cathy clues red to Alice (slot 4)"))

		hasStatus(game, Alice, 5, CardStatus.ChopMoved)
		assert(game.meta(game.state.hands(Alice.ordinal)(3)).trash)
		assertEquals(game.common.thinksPlayables(game, Alice.ordinal).length, 0)

	test("prefers interpreting a tempo clue over tcm"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b4", "g4", "r5", "r4"),
			Vector("g3", "y4", "y1", "y5", "b3"),
		),
			starting = Cathy,
			playStacks = Some(Vector(3, 0, 0, 0, 0)),
			init =
				preClue[HGroup](Alice, 5, Vector("5")) andThen
				preClue[HGroup](Alice, 4, Vector("4"))
		)
		.pipe(takeTurn("Cathy clues red to Alice (slots 1,4,5)"))

		// Slots 2 and 3 should not be chop moved.
		hasStatus(game, Alice, 2, CardStatus.None)
		hasStatus(game, Alice, 3, CardStatus.None)

	test("finesses into chop moved cards"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b4", "g4", "r5", "r4")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 1, 1, 1, 1))
		)
		.pipe(takeTurn("Bob clues 1 to Alice (slots 2,3,4)"))
		.pipe(takeTurn("Alice discards r1 (slot 2)"))
		.pipe(takeTurn("Bob clues 4 to Alice (slot 1)"))
		.pipe(takeTurn("Alice plays r2 (slot 2)"))

		// Slot 5 should be finessed as r3.
		hasStatus(game, Alice, 5, CardStatus.Finessed)
		hasInfs(game, None, Alice, 5, Vector("r3"))

	test("focuses a filled-in 5 rather than trash"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "r1", "p1", "p1", "r5"),
			Vector("b4", "g4", "g4", "y4", "y4")
		),
			starting = Cathy,
			playStacks = Some(Vector(4, 0, 0, 0, 5)),
			init = preClue(Bob, 5, Seq("5"))
		)
		.pipe(takeTurn("Cathy clues red to Bob"))

		// Bob is not chop moved.
		hasStatus(game, Bob, 4, CardStatus.None)

class CM5 extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("doesn't interpret a false 5cm"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "r4", "g4", "r3", "r5")
		),
			starting = Bob,
			clueTokens = 5,
			init = _.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Bob clues 5 to Alice (slots 3,5)"))

		hasStatus(game, Alice, 4, CardStatus.PermissionToDiscard)

class OrderCM extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("will not ocm trash"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "r4", "g4", "g4", "r1")
		),
			starting = Bob,
			playStacks = Some(Vector(2, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Bob clues 1 to Alice (slots 3,4)"))
		.pipe(takeTurn("Alice plays b1 (slot 3)"))

		assertEquals(game.lastMove, Some(PlayInterp.Mistake))
		hasStatus(game, Bob, 5, CardStatus.ChopMoved)

	test("interprets an ocm skipping a player"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b1", "g1", "r1", "r5"),
			Vector("y4", "r4", "g4", "r4", "b5")
		),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 5 to Alice (slot 5)"))
		.pipe(takeTurn("Alice clues 1 to Bob"))
		.pipe(takeTurn("Bob plays b1", "r1"))

		hasStatus(game, Alice, 4, CardStatus.ChopMoved)

	test("interprets an ocm that bombs"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b1", "g1", "r1", "r5"),
			Vector("y4", "r4", "g4", "r4", "b5")
		),
			playStacks = Some(Vector(0, 0, 2, 0, 0))
		)
		.pipe(takeTurn("Alice clues 1 to Bob"))
		.pipe(takeTurn("Bob bombs g1", "r1"))

		hasStatus(game, Cathy, 5, CardStatus.ChopMoved)

	test("overrides chop focus with a new fresh 1"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "r5", "b1", "g1", "r1")
		))
		.pipe(takeTurn("Alice clues 1 to Bob"))
		.pipe(takeTurn("Bob plays g1", "y1"))	// OCM once
		.pipe(takeTurn("Alice clues 1 to Bob"))
		.pipe(takeTurn("Bob plays y1", "p4"))

		// Slot 4 is not chop moved.
		hasStatus(game, Alice, 4, CardStatus.PermissionToDiscard)

	test("doesn't try to ocm with one 1 left to play"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "r4", "y4", "y4", "g4")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 1, 1, 0, 0)),
			variant = TestVariant.Brown5
		)
		.pipe(takeTurn("Bob clues 1 to Alice (slots 3,4)"))

		// Only slot 4 is playable.
		assertEquals(game.common.thinksPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(3)))

	test("doesn't try to ocm with a potentially trash 1"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "y4", "g4", "b4", "b4"),
			Vector("r4", "y4", "g4", "p4", "p5")
		),
			playStacks = Some(Vector(1, 1, 1, 0, 0)),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 1 to Alice (slots 3,4,5)"))

		// Since there are only 2 good 1's left, only slots 4 and 5 are playable.
		// Alice should just play slot 5 rather than trying to OCM p5.
		assertEquals(game.common.thinksPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(3), game.state.hands(Alice.ordinal)(4)))
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Play(game.state.hands(Alice.ordinal)(4)))

	test("interprets a double ocm"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "p4", "y4", "b4", "g4"),
			Vector("r4", "p4", "y4", "b4", "g4")
		),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 1 to Alice (slots 1,2,3,4)"))
		.pipe(takeTurn("Alice plays r1 (slot 1)"))

		hasStatus(game, Bob, 5, CardStatus.ChopMoved)
		hasStatus(game, Bob, 4, CardStatus.ChopMoved)

	test("interprets a double ocm in 2p"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "p4", "y4", "b4", "g4")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues 1 to Alice (slots 1,2,3,4)"))
		.pipe(takeTurn("Alice plays r1 (slot 2)"))

		hasStatus(game, Bob, 5, CardStatus.ChopMoved)
		hasStatus(game, Bob, 4, CardStatus.ChopMoved)

	test("interprets a triple ocm in 2p"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "p4", "y4", "b4", "g4")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues 1 to Alice (slots 1,2,3,4)"))
		.pipe(takeTurn("Alice plays r1 (slot 1)"))

		hasStatus(game, Bob, 5, CardStatus.ChopMoved)
		hasStatus(game, Bob, 4, CardStatus.ChopMoved)
		hasStatus(game, Bob, 3, CardStatus.ChopMoved)

class GeneralCM extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("interprets new focus correctly"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b3", "g3", "r3", "r5")
		),
			starting = Bob,
			init = (game) =>
				game.withMeta(game.state.hands(Alice.ordinal)(3))(_.copy(status = CardStatus.ChopMoved))
					.withMeta(game.state.hands(Alice.ordinal)(4))(_.copy(status = CardStatus.ChopMoved))
		)
		.pipe(takeTurn("Bob clues purple to Alice (slots 2,5)"))

		hasInfs(game, None, Alice, 2, Vector("p1"))

	test("interprets focus touching only cm correctly"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b3", "g3", "r3", "r5")
		),
			starting = Bob,
			init = (game) =>
				game.withMeta(game.state.hands(Alice.ordinal)(3))(_.copy(status = CardStatus.ChopMoved))
					.withMeta(game.state.hands(Alice.ordinal)(4))(_.copy(status = CardStatus.ChopMoved))
		)
		.pipe(takeTurn("Bob clues purple to Alice (slots 4,5)"))

		hasInfs(game, None, Alice, 4, Vector("p1"))

	test("interprets focus touching only cm and clued correctly"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b3", "g3", "r3", "r5")
		),
			starting = Bob,
			init = (game) =>
				game.withMeta(game.state.hands(Alice.ordinal)(3))(_.copy(status = CardStatus.ChopMoved))
					.withMeta(game.state.hands(Alice.ordinal)(4))(_.copy(status = CardStatus.ChopMoved))
		)
		.pipe(takeTurn("Bob clues purple to Alice (slots 2,3,4,5)"))
		.pipe(takeTurn("Alice plays p1 (slot 3)"))
		.pipe(takeTurn("Bob clues purple to Alice (slots 3,4,5)"))

		hasInfs(game, None, Alice, 3, Vector("p2"))

	test("prioritizes new cards over gt-eliminated chop moved cards"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b1", "g1", "r5", "r2"),
			Vector("y2", "b2", "p3", "y1", "r4")
		),
			playStacks = Some(Vector(1, 5, 5, 5, 5)),
			discarded = Vector("r3", "r4"),
			clueTokens = 4,
		)
		.pipe(takeTurn("Alice clues 5 to Bob"))			// known r5 stall
		.pipe(takeTurn("Bob clues 4 to Cathy"))			// r4 save
		.pipe(takeTurn("Cathy clues 1 to Alice (slot 4)"))	// TCM, saving slot 5 (r3)

		.pipe(takeTurn("Alice discards b1 (slot 4)"))	// draws r2 in slot 1
		.pipe(takeTurn("Bob clues red to Cathy"))		// reverse finesse on r4
		.tap: g =>
			hasInfs(g, None, Alice, 1, Vector("r2"))

		.pipe(takeTurn("Cathy discards y1", "r1"))
		.tap: g =>
			assertEquals(g.takeAction.unsafeRunSync(), PerformAction.Play(g.state.hands(Alice.ordinal)(0)))

		.pipe(takeTurn("Alice plays r2 (slot 1)"))
		.pipe(takeTurn("Bob discards r2", "p2"))
		.pipe(takeTurn("Cathy discards p3", "y4"))

		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Play(game.state.hands(Alice.ordinal)(1)))

	test("symmetrically elminates against cm cards"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b1", "g1", "r3", "r2"),
			Vector("p4", "b2", "y1", "p3", "y4")
		),
			starting = Bob,
			playStacks = Some(Vector(4, 5, 5, 5, 5)),
			clueTokens = 2
		)
		.pipe(takeTurn("Bob clues 1 to Cathy"))			// cm trash
		.pipe(takeTurn("Cathy clues red to Alice (slots 2,3)"))

		hasInfs(game, None, Alice, 2, Vector("r5"))

		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Play(game.state.hands(Alice.ordinal)(1)))

	test("writes an accidental chop move"):
		val game = setup(HGroup.atLevel(4), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "y4", "g4", "b4", "p4"),
			Vector("r4", "y4", "g4", "b4", "p4")
		),
			starting = Cathy,
			clueTokens = 2
		)
		.pipe(takeTurn("Cathy discards b4", "p3"))

		hasStatus(game, Cathy, 5, CardStatus.ChopMoved)
