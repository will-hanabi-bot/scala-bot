package tests.hgroup.level11

import cats.effect.unsafe.implicits.global

import scala_bot.basics._
import scala_bot.test.{fullyKnown, hasInfs, hasStatus, Player, preClue, setup, takeTurn, TestVariant}, Player._
import scala_bot.hgroup.HGroup

import scala_bot.utils.{pipe, tap}
import scala_bot.logger.{Logger, LogLevel}

class General extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("understands a bluff"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b3", "r1", "b1", "g5", "p2"),
			Vector("p1", "r4", "b5", "b2", "y4")
		),
			playStacks = Some(Vector(2, 2, 2, 2, 2))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))
		.tap: g =>
			hasStatus(g, Bob, 1, CardStatus.Bluffed)
		.pipe(takeTurn("Bob plays b3", "y5"))

		hasInfs(game, None, Cathy, 2, Vector("r4"))

	test("understands a bluff even if duplicating"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g3", "r2", "b4", "b2"),
			Vector("y1", "r4", "p4", "r4"),
			Vector("b2", "g1", "p3", "r3")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues 2 to Bob"))
		.pipe(takeTurn("Bob clues red to Donald"))
		.tap: g =>
			// hasStatus(g, Cathy, 1, CardStatus.MaybeBluffed)
			hasStatus(g, Cathy, 1, CardStatus.Bluffed)
		.pipe(takeTurn("Cathy plays y1", "p5"))

		hasInfs(game, None, Donald, 4, Vector("r3"))

	test("plays into a bluff"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "r1", "y1", "g5", "p2"),
			Vector("p1", "r4", "b5", "b2", "y4")
		),
			starting = Cathy,
			playStacks = Some(Vector(2, 2, 2, 2, 2))
		)
		.pipe(takeTurn("Cathy clues blue to Bob"))
		.tap: g =>
			// hasStatus(g, Alice, 1, CardStatus.FMaybeBluffed)
			hasStatus(g, Alice, 1, CardStatus.Bluffed)
			// hasInfs(g, None, Alice, 1, Vector("b3"))
			assertEquals(g.takeAction.unsafeRunSync(), PerformAction.Play(g.state.hands(Alice.ordinal)(0)))
		.pipe(takeTurn("Alice plays r3 (slot 1)"))

		hasInfs(game, None, Bob, 1, Vector("b4"))

	test("plays into a known bluff"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y2", "g2", "g2", "b2"),
			Vector("p4", "b1", "b1", "b1", "y3")
		),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues blue to Bob"))
		.tap: g =>
			hasStatus(g, Alice, 1, CardStatus.Bluffed)
			hasInfs(g, None, Alice, 1, Vector("r1", "y1", "g1", "b1", "p1"))
			assertEquals(g.takeAction.unsafeRunSync(), PerformAction.Play(g.state.hands(Alice.ordinal)(0)))
		.pipe(takeTurn("Alice plays r1 (slot 1)"))

		hasInfs(game, None, Bob, 5, Vector("b2"))

	test("receives a simple bluff with rank disconnect"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "r1", "y1", "g5", "p2"),
			Vector("p1", "r4", "b5", "b2", "y4")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 2, 1, 0, 0))
		)
		.pipe(takeTurn("Bob clues 3 to Alice (slot 2)"))
		.pipe(takeTurn("Cathy plays p1", "y5"))

		hasInfs(game, None, Alice, 2, Vector("r3", "g3"))

	test("receives a bluff with rank disconnect in pink"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y2", "g2", "g2", "b2"),
			Vector("i1", "b4", "r4", "g3", "y3")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 0, 0, 0, 0)),
			variant = TestVariant.Pink5
		)
		.pipe(takeTurn("Bob clues 3 to Alice (slot 3)"))
		.pipe(takeTurn("Cathy plays i1", "b5"))

		hasInfs(game, None, Alice, 3, Vector("r3"))

	test("doesn't perform a certain discard when possibly bluffed"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r1", "r4", "g2", "p5"),
			Vector("r2", "g4", "b4", "b4"),
			Vector("g1", "r2", "y4", "y4")
		),
			starting = Donald
		)
		.pipe(takeTurn("Donald clues red to Cathy"))	// finessing r1
		.pipe(takeTurn("Alice clues 5 to Bob"))
		.pipe(takeTurn("Bob plays r1", "p4"))
		.pipe(takeTurn("Cathy discards r2", "y5"))		// layered gd on Donald

		.pipe(takeTurn("Donald clues green to Bob"))

		// hasStatus(game, Alice, 1, CardStatus.FMaybeBluffed)
		hasStatus(game, Alice, 1, CardStatus.Bluffed)
		assert(!game.findDiscardable(Alice.ordinal).contains(game.state.hands(Alice.ordinal)(0)))

	test("doesn't allow a baton target to be a bluff"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("y3", "y4", "p4", "p4"),
			Vector("r2", "y4", "g4", "b4"),
			Vector("r4", "r1", "b4", "g4")
		),
			clueTokens = 5,
			init = fullyKnown(Alice, 3, "r2")
		)
		.pipe(takeTurn("Alice discards r2 (slot 3)"))		// baton to Cathy
		.pipe(takeTurn("Bob clues 1 to Donald"))
		.pipe(takeTurn("Cathy clues blue to Alice (slot 4)"))
		.pipe(takeTurn("Donald plays r1", "b3"))

		.pipe(takeTurn("Alice plays b1 (slot 4)"))
		.pipe(takeTurn("Bob clues blue to Donald"))			// finessing Alice for b2
		.tap: g =>
			hasStatus(g, Alice, 1, CardStatus.Finessed)
			hasInfs(g, None, Alice, 1, Vector("b2"))
		.pipe(takeTurn("Cathy plays r2", "p3"))
		.pipe(takeTurn("Donald clues 5 to Alice (slot 4)"))

		hasStatus(game, Alice, 1, CardStatus.Finessed)
		hasInfs(game, None, Alice, 1, Vector("b2"))
		assertEquals(game.me.thinksPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(0)))

	test("finesse/bluff slot skips known cards through bd"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g3", "r4", "r5", "g1"),
			Vector("y5", "p4", "g4", "r2"),
			Vector("p2", "g2", "y4", "p3")
		),
			starting = Cathy,
			clueTokens = 5,
			playStacks = Some(Vector(2, 3, 5, 4, 1)),
			init = fullyKnown(Cathy, 2, "p4")
		)
		.pipe(takeTurn("Cathy discards p4", "b2"))
		.tap: g =>
			hasInfs(g, None, Alice, 1, Vector("p4"))
		.pipe(takeTurn("Donald clues red to Bob"))

		hasStatus(game, Alice, 2, CardStatus.Bluffed)

class IndirectBluffs extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("infers the identity of indirect bluffs"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "r1", "y1", "g5", "g3"),
			Vector("p1", "r4", "b5", "b2", "y3")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slot 4)"))
		.pipe(takeTurn("Cathy plays p1", "p2"))
		.tap: g =>
			hasInfs(g, None, Alice, 4, Vector("r2"))

		.pipe(takeTurn("Alice discards g4 (slot 5)"))
		.pipe(takeTurn("Bob clues red to Alice (slots 1,5)"))
		.pipe(takeTurn("Cathy plays p2", "p3"))

		hasInfs(game, None, Alice, 1, Vector("r3"))

	test("infers the identity of bluffed connections through self"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b4", "r1", "y1", "g5"),
			Vector("p1", "r4", "b5", "b2"),
			Vector("g4", "r4", "r5", "g3")
		),
			starting = Donald,
			clueTokens = 7
		)
		.pipe(takeTurn("Donald clues red to Alice (slots 3,4)"))
		.pipe(takeTurn("Alice plays r1 (slot 4)"))
		.pipe(takeTurn("Bob clues red to Donald"))
		.pipe(takeTurn("Cathy plays p1", "g1"))

		hasInfs(game, None, Alice, 4, Vector("r3"))

	test("infers the identity of bluffed connections through others"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b4", "r1", "y1", "g5"),
			Vector("p1", "r4", "b5", "b2"),
			Vector("g4", "b2", "r3", "r1")
		),
			starting = Cathy,
			clueTokens = 7
		)
		.pipe(takeTurn("Cathy clues red to Donald"))
		.pipe(takeTurn("Donald plays r1", "p5"))
		.pipe(takeTurn("Alice discards y4 (slot 4)"))
		.pipe(takeTurn("Bob clues red to Alice (slots 2,3)"))

		.pipe(takeTurn("Cathy plays p1", "p2"))

		hasInfs(game, None, Alice, 2, Vector("r4"))
		hasInfs(game, None, Donald, 4, Vector("r3"))

	test("connects on clued cards not in prompt position"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b4", "r1", "y1", "g5"),
			Vector("p1", "r4", "b5", "b2"),
			Vector("g4", "r5", "r3", "r1")
		),
			starting = Cathy,
			clueTokens = 7
		)
		.pipe(takeTurn("Cathy clues red to Donald"))
		.pipe(takeTurn("Donald plays r1", "p5"))
		.pipe(takeTurn("Alice discards y4 (slot 4)"))
		.pipe(takeTurn("Bob clues red to Alice (slots 2,3)"))

		.pipe(takeTurn("Cathy plays p1", "p2"))

		hasInfs(game, None, Alice, 2, Vector("r4"))
		assert(game.common.links.exists {
			case Link.Promised(orders, id, _) =>
				id == game.state.expandShort("r3") &&
				orders.size == 2 && orders.contains(13) && orders.contains(14)
			case _ => false
		})

	test("doesn't connect if unncessary"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r3", "r1", "y1", "r4"),
			Vector("b4", "r4", "b1", "b3"),
			Vector("g1", "r5", "r3", "r1")
		),
			starting = Donald,
			playStacks = Some(Vector(1, 1, 0, 0, 2))
		)
		.pipe(takeTurn("Donald clues 3 to Bob"))
		.pipe(takeTurn("Alice plays b1 (slot 1)"))
		.tap: g =>
			hasInfs(g, None, Bob, 1, Vector("r3", "y3"))
		.pipe(takeTurn("Bob clues 5 to Donald"))
		.pipe(takeTurn("Cathy clues 4 to Bob"))
		.pipe(takeTurn("Donald plays g1", "y3"))

		// p4 is a valid bluff target, without requiring the 3 to be red.
		hasInfs(game, None, Bob, 1, Vector("r3", "y3"))

	test("prefers a bluff connection when posssible"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g4", "r1", "r1", "y1", "y1"),
			Vector("r2", "b4", "b4", "p4", "p4")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 2, 0, 0, 0)),
			init =
				preClue[HGroup](Alice, 4, Seq("red")) andThen
				preClue[HGroup](Alice, 5, Seq("red"))
		)
		.pipe(takeTurn("Bob clues 4 to Alice (slot 1)"))
		.pipe(takeTurn("Cathy plays r2", "y5"))
		.tap: g =>
			// Alice's 4 can be red or yellow.
			hasInfs(g, None, Alice, 1, Vector("r4", "y4"))
		.pipe(takeTurn("Alice discards y2 (slot 3)"))

		// Alice's 4 can still be red or yellow.
		hasInfs(game, None, Alice, 2, Vector("r4", "y4"))

	test("writes the correct inferences after receiving a bluff"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("p2", "y2", "g3", "b1"),
			Vector("r4", "b1", "g5", "r2"),
			Vector("p2", "r4", "r1", "b3")
		),
			starting = Donald,
			playStacks = Some(Vector(1, 1, 0, 0, 1))
		)
		.pipe(takeTurn("Donald clues 1 to Bob"))
		.pipe(takeTurn("Alice clues yellow to Bob"))
		.pipe(takeTurn("Bob clues red to Cathy"))
		.pipe(takeTurn("Cathy clues 2 to Alice (slot 2)"))

		.pipe(takeTurn("Donald plays p2", "b2"))

		// If the 2 was blue, Donald wouldn't have played.
		hasInfs(game, None, Alice, 2, Vector("g2"))

class GuidePrinciple extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("plays over saving a playable"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("p3", "r4", "p1", "b2", "y4"),
			Vector("y2", "y3", "y5", "p1", "g4")
		),
			starting = Bob,
			playStacks = Some(Vector(0, 1, 0, 0, 1))
		)
		.pipe(takeTurn("Bob clues yellow to Cathy"))
		.pipe(takeTurn("Cathy clues blue to Bob"))

		// Alice should play instead of saving y4.
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Play(game.state.hands(Alice.ordinal)(0)))

	test("understands a bluff isn't deferred by another bluff"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b4", "p2", "b5", "b3"),
			Vector("y1", "g2", "p5", "b2"),
			Vector("g1", "y5", "b1", "g5")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slot 2)"))	// bluff on Cathy?
		.pipe(takeTurn("Cathy clues purple to Bob"))	// demonstrates not bluff

		hasInfs(game, None, Alice, 2, Vector("r1"))
		// hasStatus(game, Donald, 1, CardStatus.MaybeBluffed)
		hasStatus(game, Donald, 1, CardStatus.Bluffed)

	test("understands a bluff isn't deferred by a finesse"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b4", "p2", "b5", "b3"),
			Vector("y1", "g2", "p5", "b2"),
			Vector("p1", "y5", "b1", "g5")		// Same as above, but p1 in slot 1
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slot 2)"))	// bluff on Cathy?
		.pipe(takeTurn("Cathy clues purple to Bob"))	// demonstrates not bluff

		hasInfs(game, None, Alice, 2, Vector("r1"))
		hasStatus(game, Donald, 1, CardStatus.Finessed)

class Ambiguity extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	// Adapted from https://hanab.live/shared-replay/2066348#25
	test("understands older ambiguous finesse replaced by bluff"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b5", "r2", "p4", "b4"),
			Vector("b4", "r5", "p5", "g5"),
			Vector("r1", "y4", "r3", "y3")
		),
			starting = Cathy,
			playStacks = Some(Vector(0, 0, 0, 1, 0)),
			discarded = Vector("r4", "b3"),
			init = _.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Cathy clues red to Alice (slot 4)"))
		.tap: g =>
			// This could be r1 (play), r2 (finesse), or r4 (save).
			hasInfs(g, None, Alice, 4, Vector("r1", "r2", "r4"))
		.pipe(takeTurn("Donald clues blue to Alice (slot 3)"))
		.tap: g =>
			// Donald could be playing b2 or saving b3 possibly having to delay finesse
			hasInfs(g, None, Alice, 3, Vector("b2", "b3"))
			hasInfs(g, None, Alice, 4, Vector("r1", "r2", "r4"))
			hasStatus(g, Donald, 1, CardStatus.Finessed)
		.pipe(takeTurn("Alice discards g1 (slot 2)"))
		.pipe(takeTurn("Bob clues 5 to Cathy"))
		.pipe(takeTurn("Cathy clues 3 to Alice (slot 3)"))
		.tap: g =>
			hasStatus(g, Donald, 1, CardStatus.Bluffed)
		.pipe(takeTurn("Donald plays r1", "p2"))

		// The play should be recognized as a bluff, making
		// only the save possible as Cathy would not bluff
		// Donald for r1 duped in our hand).
		hasInfs(game, None, Alice, 4, Vector("r4"))

	test("marks overwritten finesse definite when new bluff is unambiguous"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b5", "r2", "p4", "b2"),
			Vector("b4", "r5", "p5", "g5"),
			Vector("r1", "y4", "r3", "y3")
		),
			starting = Cathy,
			playStacks = Some(Vector(0, 0, 0, 1, 0)),
			discarded = Vector("r4", "b3", "b2"),
			init = _.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Cathy clues red to Alice (slot 4)"))
		.pipe(takeTurn("Donald clues blue to Alice (slot 3)"))
		.pipe(takeTurn("Alice discards g1 (slot 2)"))
		.pipe(takeTurn("Bob clues 5 to Cathy"))
		.pipe(takeTurn("Cathy clues 3 to Alice (slot 3)"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			hasStatus(g, Donald, 1, CardStatus.Bluffed)
			assert(g.isDefinite(g.state.hands(Donald.ordinal)(0)))
		.pipe(takeTurn("Donald plays r1", "p2"))

		hasInfs(game, None, Alice, 4, Vector("r4"))

	test("doesn't replace older known finesse with bluff"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r1", "y4", "y5", "g4"),
			Vector("r5", "b4", "p5", "g4"),
			Vector("r2", "b4", "p4", "p4")
		),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 3 to Alice (slot 1)"))		// r3 through Bob + Donald, or ambiguous any 3 on Alice
		.pipe(takeTurn("Donald clues 5 to Alice (slot 4)"))
		.pipe(takeTurn("Alice clues 5 to Cathy"))
		.pipe(takeTurn("Bob plays r1", "y3"))					// proving the 3 is red, though the 2 could be ambiguous
		.tap: g =>
			hasInfs(g, None, Alice, 1, Vector("r3"))
		.pipe(takeTurn("Cathy clues yellow to Alice (slots 2,3)"))	// r2 can't be on Alice anymore
		.pipe(takeTurn("Donald plays r2", "y3"))

		// Alice has r3 and y1.
		hasInfs(game, None, Alice, 1, Vector("r3"))
		hasInfs(game, None, Alice, 3, Vector("y1"))

	test("receives direct play not confusing finesse play as bluff"):
		val game = setup(HGroup.atLevel(11), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("y3", "g1", "g1", "g4"),
			Vector("b2", "r5", "g4", "y5"),
			Vector("b1", "r3", "p3", "b3")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues 3 to Donald")) // b3 through Donald + Cathy
		.pipe(takeTurn("Cathy clues red to Alice (slot 3)"))
		.pipe(takeTurn("Donald plays b1", "p1"))

		// It's possible Alice has b1 as well, but there's no way for her to know
		// if the red clue may have bluffed Cathy's b1 or if the b1 is playing for the finesse.
		// We must assume the simpler explanation.
		hasInfs(game, None, Alice, 3, Vector("r1"))
