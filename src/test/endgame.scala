package tests

import scala_bot.reactor.Reactor
import scala_bot.hgroup.HGroup
import scala_bot.basics._
import scala_bot.lib.Frac
import scala_bot.endgame.EndgameSolver

import scala_bot.test.{Colour, fullyKnown, Player, preClue, setup, takeTurn, TestVariant}, Player._
import scala_bot.logger.{Logger, LogLevel}
import scala_bot.utils.{pipe}

class Endgame extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("it clues to start b45 endgame"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b4", "y1", "g1", "b5"),
			Vector("g1", "b1", "b1", "r5"),
			Vector("b4", "p1", "p1", "r1"),
		),
			playStacks = Some(Vector(4, 4, 5, 3, 5)),
			discarded = Vector(
				"r2", "r3",
				"y2", "y3",
				"g2", "g3", "g4",
				"b2", "b3",
				"p2", "p3", "p4"
			),	// Missing: r1, y1, r4, y4
			init =
				fullyKnown[Reactor](Alice, 1, "y5") andThen
				fullyKnown[Reactor](Bob, 1, "b4") andThen
				fullyKnown[Reactor](Bob, 4, "b5") andThen
				fullyKnown[Reactor](Cathy, 4, "r5") andThen
				fullyKnown[Reactor](Donald, 1, "b4")
		)

		assertEquals(game.state.cardsLeft, 1)

		EndgameSolver().solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((perform, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				assertEquals(winrate, Frac.one)
				assert(perform.isClue)

	test("it clues to start endgame on a_double player"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g5", "y4", "g1", "r1"),
			Vector("g1", "b1", "b1", "r1"),
			Vector("y4", "p1", "p1", "y5"),
		),
			playStacks = Some(Vector(5, 3, 4, 5, 5)),
			discarded = Vector(
				"r2", "r3",
				"y2", "y3",
				"g2", "g3",
				"b2", "b3",
				"p2", "p3", "p4"
			),	// Missing: y1, y1, r4, g4, b4
			init =
				fullyKnown[Reactor](Bob, 1, "g5") andThen
				fullyKnown[Reactor](Bob, 2, "y4") andThen
				fullyKnown[Reactor](Donald, 1, "y4") andThen
				fullyKnown[Reactor](Donald, 4, "y5")
		)

		assertEquals(game.state.cardsLeft, 1)

		EndgameSolver().solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((perform, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				assertEquals(winrate, Frac.one)
				assert(perform.isClue)

	test("it plays to start simple endgame"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r1", "r1", "y1", "b5"),
			Vector("g1", "g1", "y1", "p1"),
			Vector("b1", "b1", "p1", "r5"),
		),
			playStacks = Some(Vector(3, 5, 5, 4, 5)),
			discarded = Vector(
					  "r3",
					  "y3", "y4",
					  "g3", "g4",
				"b2", "b3", "b4",
				"p2", "p3",	"p4"
			),	// Missing: r2, y2, b2
			init =
				fullyKnown[Reactor](Alice, 1, "r4") andThen
				fullyKnown[Reactor](Alice, 2, "r4") andThen
				fullyKnown[Reactor](Bob, 4, "b5") andThen
				fullyKnown[Reactor](Donald, 4, "r5")
		)

		assertEquals(game.state.cardsLeft, 1)

		EndgameSolver().solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((perform, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				assertEquals(winrate, Frac.one)
				assertEquals(perform, PerformAction.Play(game.state.hands(Alice.ordinal)(0)))

	test("it plays to start endgame when other has dupes"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b1", "p4", "b1", "p4"),
			Vector("r1", "y1", "g1", "p1"),
			Vector("r1", "y1", "g1", "p5"),
		),
			playStacks = Some(Vector(5, 5, 5, 5, 2)),
			discarded = Vector(
				"r2", "r3",
				"y2", "y3",
				"g2", "g3",
				"b2", "b3", "b4",
				"p2", "p3",
			),	// Missing: p1, r4, y4, g4
			init =
				fullyKnown[Reactor](Alice, 1, "p3") andThen
				fullyKnown[Reactor](Bob, 2, "p4") andThen
				fullyKnown[Reactor](Bob, 4, "p4") andThen
				fullyKnown[Reactor](Donald, 4, "p5")
		)

		assertEquals(game.state.cardsLeft, 1)

		EndgameSolver().solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((perform, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				assertEquals(winrate, Frac.one)
				// Alice should play p3.
				assertEquals(perform, PerformAction.Play(game.state.hands(Alice.ordinal)(0)))

	test("it plays to start a complex endgame where all cards are seen"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "r1", "g1", "p5", "p2"),
			Vector("g1", "b1", "r4", "r1", "g5"),
		),
			playStacks = Some(Vector(3, 5, 4, 5, 1)),
			discarded = Vector(
				"r2", "r3",
				"y2", "y3", "y4",
				"g2", "g3", "g4",
				"b2", "b3", "b4",
				"p2", "p3"
			),	// Missing: y1, y1, p1, p1, p4
			init =
				// fullyKnown(Alice, 1, "p1")
				fullyKnown[Reactor](Alice, 2, "p3") andThen
				fullyKnown[Reactor](Alice, 3, "p4") andThen
				fullyKnown[Reactor](Alice, 4, "r5") andThen
				fullyKnown[Reactor](Alice, 5, "r4") andThen
				fullyKnown[Reactor](Bob, 4, "p5") andThen
				fullyKnown[Reactor](Bob, 5, "p2") andThen
				fullyKnown[Reactor](Cathy, 5, "g5")
		)

		assertEquals(game.state.cardsLeft, 4)

		// Alice plays r4 (3 left), Bob plays p2 (2 left), Cathy stalls
		// Alice plays p3 (1 left), Bob stalls, Cathy stalls
		// Alice plays p4 (0 left), Bob plays p5, Cathy plays g5
		// Alice plays r5.
		EndgameSolver().solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((perform, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				assertEquals(winrate, Frac.one)
				// Alice should play r4.
				assertEquals(perform, PerformAction.Play(game.state.hands(Alice.ordinal)(4)))

	test("it calculates basic winrate correctly"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "r1", "g1", "y1", "r4"),
			Vector("b1", "r1", "g1", "y1", "r5"),
		),
			playStacks = Some(Vector(2, 4, 5, 5, 5)),
			discarded = Vector(
				"r2", "r3",
				"y2", "y3",
				"g2", "g3",
				"b2", "b3", "b4",
				"p2", "p3", "p4"
			),	// Missing: p1, p1, r4, y4, g4, y5
			clueTokens = 0,
			init =
				fullyKnown[Reactor](Alice, 5, "r3") andThen
				fullyKnown[Reactor](Bob, 5, "r4") andThen
				fullyKnown[Reactor](Cathy, 5, "r5")
		)

		assertEquals(game.state.cardsLeft, 2)

		EndgameSolver(monteCarlo = false).solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((perform, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				// We win if either Bob draws y5 (and we clue), or we draw y5 (and yolo). There are 6 locations that y5 could be.
				assertEquals(winrate, Frac(1, 3))
				// Alice should play r3.
				assertEquals(perform, PerformAction.Play(game.state.hands(Alice.ordinal)(4)))

	test("it wins an unconventional rainbow endgame in Reactor"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "r1", "m1", "m5", "y5"),
			Vector("b1", "r1", "g1", "y1", "m4"),
		),
			playStacks = Some(Vector(5, 4, 5, 5, 3)),
			clueTokens = 1,
			variant = TestVariant.Rainbow5,
			discarded = Vector(
				"r2", "r3",
				"y2", "y3",
				"g2", "g3",
				"b2", "b3", "b4",
				"m2", "m3", "m4"
			),	// Missing: y1, g1, m1, r4, y4, g4
			init =
				preClue[Reactor](Bob, 4, Seq("5")) andThen
				preClue[Reactor](Bob, 5, Seq("5")) andThen
				preClue[Reactor](Cathy, 5, Seq("4", "yellow", "blue"))
		)

		assertEquals(game.state.cardsLeft, 1)

		EndgameSolver(monteCarlo = false).solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((perform, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				assertEquals(winrate, Frac.one)
				assert(perform match
					case PerformAction.Colour(1, colour) => colour != Colour.Yellow.ordinal
					case _ => false)

	test("it wins an unconventional rainbow endgame in H"):
		val game = setup(HGroup.atLevel(10), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "r1", "m1", "m5", "y5"),
			Vector("b1", "r1", "g1", "y1", "m4"),
		),
			playStacks = Some(Vector(5, 4, 5, 5, 3)),
			clueTokens = 1,
			variant = TestVariant.Rainbow5,
			discarded = Vector(
				"r2", "r3",
				"y2", "y3",
				"g2", "g3",
				"b2", "b3", "b4",
				"m2", "m3", "m4"
			),	// Missing: y1, g1, m1, r4, y4, g4
			init =
				preClue[HGroup](Bob, 4, Seq("5")) andThen
				preClue[HGroup](Bob, 5, Seq("5")) andThen
				preClue[HGroup](Cathy, 5, Seq("4", "yellow", "blue"))
		)

		assertEquals(game.state.cardsLeft, 1)

		EndgameSolver(monteCarlo = true).solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((perform, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				assertEquals(winrate, Frac.one)
				assert(perform match
					case PerformAction.Colour(1, colour) => colour != Colour.Yellow.ordinal
					case _ => false)

	test("it completes an early endgame"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b2", "y4", "p4", "y3", "b5"),
			Vector("p1", "g1", "g2", "b1", "g3"),
		),
			playStacks = Some(Vector(5, 5, 5, 3, 4)),
			discarded = Vector(
				"r1", "r1",
				"y1",
				"b1", "b4",
				"p1", "p3"
			),	// Missing: r2, y1, g4, b3, b4, p5
			clueTokens = 5,
			init =
				fullyKnown[Reactor](Alice, 2, "r3") andThen
				fullyKnown[Reactor](Alice, 3, "r4") andThen
				fullyKnown[Reactor](Alice, 4, "p2") andThen
				fullyKnown[Reactor](Alice, 5, "g1") andThen
				preClue[Reactor](Bob, 5, Seq("5")) andThen
				preClue[Reactor](Cathy, 4, Seq("blue")) andThen
				fullyKnown[Reactor](Cathy, 5, "g3")
		)

		assertEquals(game.state.cardsLeft, 6)

		EndgameSolver(monteCarlo = false).solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((_, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				// We only lose if b4 is on the bottom.
				assert(winrate > Frac(2, 3), s"got winrate $winrate, expected > 2/3")

	test("ends an endgame as quickly as possible"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("o5", "o1", "g4", "r1", "y1"),
			Vector("g2", "g3", "b4", "b2", "b5"),
		),
			playStacks = Some(Vector(5, 5, 5, 4, 4)),
			discarded = Vector(
				"y1", "y2",
				"g1", "g1",
				"o1", "o2", "o3", "o4"
			),	// Missing: r2, y4, y3, b3, b1, b1, r4
			clueTokens = 5,
			variant = TestVariant.Omni5,
			init = fullyKnown[Reactor](Cathy, 5, "b5")
		)

		assertEquals(game.state.cardsLeft, 4)

		EndgameSolver().solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((perform, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				assertEquals(winrate, Frac.one)
				assert(perform match
					case p: PerformAction.Colour => p.receiver == Bob.ordinal
					case p: PerformAction.Rank   => p.receiver == Bob.ordinal && p.value == 5
					case p =>
						println(s"chose ${p.fmt(game)} instead of cluing colour/5 to Bob!")
						false
				)

	test("tries bombing slot 1 in the final round"):
		val game = setup(Reactor.apply, Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r5", "y1", "g1", "b1", "p1"),
			Vector("r1", "y1", "g1", "b1", "p1"),
		),
			starting = Cathy,
			playStacks = Some(Vector(4, 4, 5, 5, 5)),
			discarded = Vector(
				"r2", "r3",
				"y2", "y3",
				"g2", "g3",
				"b2", "b3",
				"p2", "p3", "p4"
			),	// Missing: r1, r4, y5, y4, g4, b4
			clueTokens = 0,
			init = fullyKnown[Reactor](Bob, 1, "r5")
		)
		.pipe(takeTurn("Cathy discards p1", "r1"))

		assertEquals(game.state.cardsLeft, 0)

		EndgameSolver().solve(game) match
			case Left(msg) => throw new Exception(s"Game should be winnable! $msg")
			case Right((perform, winrate, targetScore)) =>
				assertEquals(targetScore, 25)
				assert(winrate > Frac.zero)
				assert(perform match
					case p: PerformAction.Play => p.order == game.state.hands(Alice.ordinal)(0)
					case _ => false
				)
