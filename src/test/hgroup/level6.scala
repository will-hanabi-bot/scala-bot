package tests.hgroup.level6

import scala_bot.basics._
import scala_bot.test.{hasInfs, hasStatus, Player, preClue, setup, takeTurn}, Player._
import scala_bot.hgroup.HGroup

import scala_bot.utils.{pipe, tap}
import scala_bot.logger.{Logger, LogLevel}

class General extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("understands a tccm"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r1", "r2", "g4", "r5", "b4"),
			Vector("g1", "b3", "r2", "y3", "p3")
		))
		.pipe(takeTurn("Alice clues red to Bob"))
		.pipe(takeTurn("Bob plays r1", "y5"))
		.pipe(takeTurn("Cathy clues 2 to Bob"))

		hasStatus(game, Bob, 5, CardStatus.ChopMoved)

	test("understands a tccm on a stomped prompt"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g4", "b4", "y5", "r2"),
			Vector("p3", "y3", "b1", "b4"),
			Vector("p4", "g1", "y1", "b5")
		),
			playStacks = Some(Vector(1, 2, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues 2 to Bob"))
		.pipe(takeTurn("Bob clues 5 to Donald"))
		.pipe(takeTurn("Cathy clues 3 to Alice (slots 2,3)"))
		.tap: g =>
			// The 3 clue could be r3 through Bob's r2, or y3 (playable now).
			hasInfs(g, None, Alice, 2, Vector("r3", "y3"))
		.pipe(takeTurn("Donald clues red to Bob"))

		// Donald cluing red to Bob stomps the r2 prompt, proving Alice has y3 and chop moving Bob's y5.
		hasInfs(game, None, Alice, 2, Vector("y3"))
		hasStatus(game, Bob, 3, CardStatus.ChopMoved)

	test("understands a tccm that cancels a symmetric waiting connection"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r4", "g4", "r5", "y2"),
			Vector("b3", "y3", "y3", "b4"),
			Vector("p4", "g1", "r4", "b5")
		),
			starting = Donald,
			playStacks = Some(Vector(0, 1, 2, 2, 1)),
			init = preClue[HGroup](Bob, 4, Vector("2"))
		)
		.pipe(takeTurn("Donald clues 4 to Cathy"))
		.tap: g =>
			// Cathy's b3 is finessed for b4, while Bob's y2 + Cathy's slot 1 form a symmetric y4 connection.
			hasStatus(g, Cathy, 1, CardStatus.Finessed)
		.pipe(takeTurn("Alice clues yellow to Bob"))

		// Cancelling the symmetric y4 connection should not prevent yellow to Bob from being a TCCM.
		hasStatus(game, Bob, 3, CardStatus.ChopMoved)

	test("understands a tccm on self"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g2", "y5", "g4", "r5", "b4"),
			Vector("g1", "b3", "r2", "y3", "p3")
		),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues red to Alice (slots 1,2)"))
		.pipe(takeTurn("Alice plays r1 (slot 1)"))
		.pipe(takeTurn("Bob clues 2 to Alice (slot 2)"))

		hasStatus(game, Alice, 5, CardStatus.ChopMoved)

	test("recognizes a tempo clue stall"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g1", "g2", "r4", "y3"),
			Vector("b5", "y5", "g5", "r5"),
			Vector("b4", "p3", "g1", "g1")
		),
			starting = Donald
		)
		.pipe(takeTurn("Donald clues 5 to Cathy"))
		.pipe(takeTurn("Alice clues green to Bob"))
		.pipe(takeTurn("Bob plays g1 (slot 1)", "y2"))
		.pipe(takeTurn("Cathy clues 2 to Bob"))

		hasStatus(game, Bob, 4, CardStatus.None)

	test("doesn't tccm if getting a chop moved card"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g1", "g2", "r1", "y2"),
			Vector("b5", "y5", "g5", "r5"),
			Vector("b4", "p3", "g1", "g4")
		),
			starting = Donald,
			playStacks = Some(Vector(1, 1, 1, 1, 1))
		)
		.pipe(takeTurn("Donald clues 1 to Bob"))
		.pipe(takeTurn("Alice clues yellow to Bob"))

		hasStatus(game, Bob, 2, CardStatus.None)

	test("doesn't tccm if getting a playable in other hand"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("p1", "p2", "r1", "y1"),
			Vector("b2", "y5", "g3", "y3"),
			Vector("b4", "p4", "g1", "g1")
		),
			starting = Cathy,
			playStacks = Some(Vector(2, 2, 2, 2, 0)),
			discarded = Vector("y3")
		)
		.pipe(takeTurn("Cathy clues purple to Bob"))
		.pipe(takeTurn("Donald clues 3 to Cathy"))
		.pipe(takeTurn("Alice clues 2 to Bob"))		// p2 play unlocks Cathy's touched g3

		hasStatus(game, Bob, 4, CardStatus.None)

	test("doesn't tccm if the card was already playing symmetrically"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b2", "r3", "r1", "y1"),
			Vector("p1", "y5", "g3", "y3"),
			Vector("b4", "p4", "g1", "g1")
		),
		)
		.pipe(takeTurn("Alice clues purple to Cathy"))
		.pipe(takeTurn("Bob clues purple to Cathy"))

		hasStatus(game, Cathy, 4, CardStatus.None)

	test("tccms if a card was already playing but unknown"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r1", "y1", "r4", "r4", "y4"),
			Vector("g4", "g4", "b4", "b4", "y2")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues 2 to Cathy"))
		.pipe(takeTurn("Cathy clues 1 to Bob"))
		.pipe(takeTurn("Alice clues yellow to Cathy"))

		hasStatus(game, Cathy, 4, CardStatus.ChopMoved)

	// test("doesn't tccm if the card was already playing asymmetrically 1"):
	// 	val game = setup(HGroup.atLevel(6), Vector(
	// 		Vector("xx", "xx", "xx", "xx"),
	// 		Vector("b2", "r5", "p4", "p3"),
	// 		Vector("p5", "y5", "g3", "y3"),
	// 		Vector("b4", "p4", "g1", "g1")
	// 	),
	// 		starting = Cathy,
	// 		playStacks = Some(Vector(0, 0, 0, 0, 2))
	// 	)
	// 	.pipe(takeTurn("Cathy clues purple to Bob"))
	// 	.pipe(takeTurn("Donald clues 5 to Alice (slot 4)"))
	// 	.pipe(takeTurn("Alice clues 4 to Bob"))

	// 	hasStatus(game, Bob, 2, CardStatus.None)

	test("prefers interpreting a tccm over tcm"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b4", "g4", "r5", "r4"),
			Vector("g3", "y4", "y1", "y5", "b3")
		),
			starting = Cathy,
			playStacks = Some(Vector(4, 0, 0, 0, 0)),
			init = preClue[HGroup](Alice, 5, Vector("5"))
		)
		.pipe(takeTurn("Cathy clues red to Alice (slots 2,5)"))

		// Slot 4 should be chop moved, but not slot 3.
		hasStatus(game, Alice, 4, CardStatus.ChopMoved)
		hasStatus(game, Alice, 3, CardStatus.None)

class FocusShifting extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("interprets a simple focus shift"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "y4", "g4", "b4", "p4"),
			Vector("r4", "y4", "g4", "b4", "p4")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues blue to Alice (slots 2,3)"))
		.pipe(takeTurn("Cathy clues blue to Alice (slots 2,3)"))

		// Note that this also causes a tempo clue chop move.
		hasInfs(game, None, Alice, 2, Vector("b1"))
		hasInfs(game, None, Alice, 3, Vector("b2"))

	test("interprets a focus shift when touching a finessed card"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r4", "y4", "g4", "b4"),
			Vector("r4", "y4", "g4", "b4"),
			Vector("r2", "p4", "p4", "y3")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Donald"))
		.tap: g =>
			hasInfs(g, None, Alice, 1, Vector("r1"))
		.pipe(takeTurn("Cathy clues red to Alice (slots 1,3)"))

		hasInfs(game, None, Alice, 3, Vector("r3"))

	// Adapted from https://hanab.live/shared-replay/2083283#42
	test("understands focus shifted finesse"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("y5", "b3", "b4", "r4"),
			Vector("b1", "b1", "y3", "b4"),
			Vector("r3", "r1", "r1", "g3")
		),
			starting = Donald,
			playStacks = Some(Vector(1, 2, 2, 2, 5)),
			discarded = Vector("g4", "r4")
		)
		.pipe(takeTurn("Donald clues 4 to Bob")) // 4 save
		.pipe(takeTurn("Alice clues blue to Bob")) // b3, b4 play.
		.tap: g =>
			hasInfs(g, None, Bob, 2, Vector("b3"))
			hasInfs(g, None, Bob, 3, Vector("b4"))
		.pipe(takeTurn("Bob plays b3", "r2"))
		.pipe(takeTurn("Cathy clues 4 to Bob")) // focus shift finesses r4.

		// No 4's are playable so this must be a finesse.
		hasStatus(game, Bob, 1, CardStatus.Finessed)
		hasInfs(game, None, Bob, 1, Vector("r2"))
		hasStatus(game, Donald, 1, CardStatus.Finessed)
		hasInfs(game, None, Donald, 1, Vector("r3"))
		hasInfs(game, None, Bob, 4, Vector("r4", "g4"))

	test("receives a focus shifted finesse"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b1", "b1", "y3", "b4"),
			Vector("r3", "r1", "r1", "g3"),
			Vector("y4", "p1", "p2", "p3")
		),
			starting = Cathy,
			playStacks = Some(Vector(1, 2, 2, 2, 5)),
			discarded = Vector("g4", "r4")
		)
		.pipe(takeTurn("Cathy clues 4 to Alice (slots 3,4)")) // 4 save on slot 4
		.pipe(takeTurn("Donald clues blue to Alice (slots 2,3)")) // b3, b4 play
		.tap: g =>
			hasInfs(g, None, Alice, 2, Vector("b3"))
			hasInfs(g, None, Alice, 3, Vector("b4"))
		.pipe(takeTurn("Alice plays b3 (slot 2)"))
		.pipe(takeTurn("Bob clues 4 to Alice (slots 3,4)")) // focus shifts off known playable b4 to slot 4

		// Both r4 (self-finesse r2 -> Cathy r3 -> r4) and g4 (self-finesse g3 -> g4) finesse slot 1.
		hasStatus(game, Alice, 1, CardStatus.Finessed)
		hasInfs(game, None, Alice, 1, Vector("r2", "g3"))
		hasStatus(game, Cathy, 1, CardStatus.Finessed)
		hasInfs(game, None, Cathy, 1, Vector("r3"))
		hasInfs(game, None, Alice, 4, Vector("r4", "g4"))