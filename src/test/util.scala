package scala_bot.test

import scala_bot.TableOptions
import scala_bot.basics._
import scala_bot.utils.{pipe, tap, visibleFind}

enum Colour:
	case Red, Yellow, Green, Blue, Purple

enum Player:
	case Alice, Bob, Cathy, Donald, Emily

enum TestVariant:
	case NoVariant, NoVar6, Rainbow5, Rainbow6, Black5, White5, Pink5, Brown5, Prism5, Muddy5, Cocoa5, Omni5, Null5, Orange5, DBrown5, DOrange5, PinkLPink6

val VARIANTS = Map(
	TestVariant.NoVariant	-> Variant(0, "No Variant",           Vector("Red", "Yellow", "Green", "Blue", "Purple"),  shorts = Some(Vector('r', 'y', 'g', 'b', 'p'))),
	TestVariant.NoVar6		-> Variant(1, "6 Suits",              Vector("Red", "Yellow", "Green", "Blue", "Purple", "Teal"), shorts = Some(Vector('r', 'y', 'g', 'b', 'p', 't'))),
	TestVariant.Rainbow5	-> Variant(16, "Rainbow (5 Suits)",   Vector("Red", "Yellow", "Green", "Blue", "Rainbow"), shorts = Some(Vector('r', 'y', 'g', 'b', 'm'))),
	TestVariant.Rainbow6	-> Variant(3, "Rainbow (6 Suits)",    Vector("Red", "Yellow", "Green", "Blue", "Purple", "Rainbow"), shorts = Some(Vector('r', 'y', 'g', 'b', 'p', 'm'))),
	TestVariant.Black5		-> Variant(21, "Black (5 Suits)",     Vector("Red", "Yellow", "Green", "Blue", "Black"),   shorts = Some(Vector('r', 'y', 'g', 'b', 'k'))),
	TestVariant.White5		-> Variant(22, "White (5 Suits)",     Vector("Red", "Yellow", "Green", "Blue", "White"),   shorts = Some(Vector('r', 'y', 'g', 'b', 'w'))),
	TestVariant.Pink5		-> Variant(107, "Pink (5 Suits)",     Vector("Red", "Yellow", "Green", "Blue", "Pink"),    shorts = Some(Vector('r', 'y', 'g', 'b', 'i'))),
	TestVariant.Brown5		-> Variant(70, "Brown (5 Suits)",     Vector("Red", "Yellow", "Green", "Blue", "Brown"),   shorts = Some(Vector('r', 'y', 'g', 'b', 'n'))),
	TestVariant.Prism5		-> Variant(1465, "Prism (5 Suits)",   Vector("Red", "Yellow", "Green", "Blue", "Prism"),   shorts = Some(Vector('r', 'y', 'g', 'b', 'i'))),
	TestVariant.Muddy5		-> Variant(161, "Muddy Rainbow (5 Suits)", Vector("Red", "Yellow", "Green", "Blue", "Muddy Rainbow"), shorts = Some(Vector('r', 'y', 'g', 'b', 'm'))),
	TestVariant.Cocoa5		-> Variant(291, "Cocoa Rainbow (5 Suits)", Vector("Red", "Yellow", "Green", "Blue", "Cocoa Rainbow"), shorts = Some(Vector('r', 'y', 'g', 'b', 'm'))),
	TestVariant.Omni5		-> Variant(177, "Omni (5 Suits)",     Vector("Red", "Yellow", "Green", "Blue", "Omni"),    shorts = Some(Vector('r', 'y', 'g', 'b', 'o'))),
	TestVariant.Null5		-> Variant(181, "Null (5 Suits)",     Vector("Red", "Yellow", "Green", "Blue", "Null"),    shorts = Some(Vector('r', 'y', 'g', 'b', 'u'))),
	TestVariant.Orange5		-> Variant(2131, "Orange (5 Suits)",  Vector("Red", "Yellow", "Green", "Blue", "Orange"),    shorts = Some(Vector('r', 'y', 'g', 'b', 'o'))),
	TestVariant.DBrown5		-> Variant(90, "Dark Brown (5 Suits)",     Vector("Red", "Yellow", "Green", "Blue", "Dark Brown"),   shorts = Some(Vector('r', 'y', 'g', 'b', 'n'))),
	TestVariant.DOrange5	-> Variant(2135, "Dark Orange (5 Suits)",  Vector("Red", "Yellow", "Green", "Blue", "Dark Orange"),    shorts = Some(Vector('r', 'y', 'g', 'b', 'o'))),
	TestVariant.PinkLPink6	-> Variant(1296, "Pink & Light Pink (6 Suits)", Vector("Red", "Yellow", "Green", "Blue", "Pink", "Light Pink"), shorts = Some(Vector('r', 'y', 'g', 'b', 'i', 'l')))
)

val NAMES = Vector("Alice", "Bob", "Cathy", "Donald", "Emily")

def setup[G <: Game](
	constructor: (Int, State, Boolean) => G,
	hands: Vector[Vector[String]],
	playStacks: Option[Vector[Int]] = None,
	discarded: Vector[String] = Vector(),
	strikes: Int = 0,
	clueTokens: Int = 8,
	starting: Player = Player.Alice,
	variant: TestVariant | Variant = TestVariant.NoVariant,
	init: G => G = (x: G) => x
)(using ops: GameOps[G]) =
	val playerNames = NAMES.slice(0, hands.length)
	val _variant = variant match
		case v: Variant => v
		case t: TestVariant => VARIANTS(t)
	val _state = State(playerNames, 0, _variant, TableOptions(_variant.id))

	ops.copyWith(constructor(0, _state, false), GameUpdates(catchup = Some(true)))
		.pipe: g =>
			playStacks.fold(g): stacks =>
				if stacks.length != g.state.variant.suits.length then
					throw new IllegalArgumentException("Invalid play stacks length")
				ops.copyWith(g, GameUpdates(
					state = Some(g.state.copy(
						playStacks = stacks,
						baseCount = stacks.zipWithIndex
							.flatMap((stack, suitIndex) => (1 to stack).map(Identity(suitIndex, _)))
							.foldLeft(g.state.baseCount)((acc, id) => acc.updated(id.toOrd, acc(id.toOrd) + 1))
					)),
					players = Some(g.players.map(p => p.copy(
						hypoStacks = stacks,
						certainMap = stacks.zipWithIndex
							.flatMap((stack, suitIndex) => (1 to stack).map(Identity(suitIndex, _)))
							.zipWithIndex
							.foldLeft(p.certainMap):
								case (acc, (id, i)) => acc.updated(id.toOrd, acc(id.toOrd).update(63 - i, unknownTo = -1))
					))),
					common = Some(g.common.copy(
						hypoStacks = stacks,
						certainMap = stacks.zipWithIndex
							.flatMap((stack, suitIndex) => (1 to stack).map(Identity(suitIndex, _)))
							.zipWithIndex
							.foldLeft(g.common.certainMap):
								case (acc, (id, i)) => acc.updated(id.toOrd, acc(id.toOrd).update(63 - i, unknownTo = -1))
					))
				))
		.pipe: g =>
			if hands.exists(_.length > HAND_SIZE(hands.length)) then
				throw new IllegalArgumentException(s"Hand size should be ${HAND_SIZE(hands.length)} for a ${hands.length}-player game!")

			// Draw all the hands
			val drawActions =
				var orderCounter = -1
				for
					(hand, playerIndex) <- hands.zipWithIndex
					short <- hand.reverse
				yield
					orderCounter += 1
					if short == "xx" then
						DrawAction(playerIndex, orderCounter, None)
					else
						val id = g.state.expandShort(short)
						DrawAction(playerIndex, orderCounter, Some(id))

			drawActions.foldLeft(g)(_.handleAction(_))
		.pipe: g =>
			discarded.zipWithIndex.foldLeft(g):
				case (game, (short, i)) =>
					val id = game.state.expandShort(short)
					game.withState(_.withDiscard(id, 63 - g.state.score - i)).pipe: g =>
						ops.copyWith(g, GameUpdates(
							common = Some(g.common.copy(
								certainMap = g.common.certainMap.updated(id.toOrd, g.common.certainMap(id.toOrd).update(63 - g.state.score - i, unknownTo = -1)))
							),
							players = Some(g.players.map: p =>
								p.copy(certainMap = p.certainMap.updated(id.toOrd, p.certainMap(id.toOrd).update(63 - g.state.score - i, unknownTo = -1)))
							)
						))
		.tap: g =>
			for id <- g.state.variant.allIds do
				val count =	g.state.baseCount(id.toOrd) + visibleFind(g.state, g.me, id).length

				if count > g.state.cardCount(id.toOrd) then
					throw new IllegalArgumentException(s"Found $count copies of ${g.state.logId(id)}!")
		.pipe:
			_.withState: s =>
				val trashSet = s.allIds.filter(id => id.rank <= s.playStacks(id.suitIndex) || id.rank > s.maxRanks(id.suitIndex))
				s.copy(
					cardsLeft = s.cardsLeft - s.score - discarded.length,
					currentPlayerIndex = starting.ordinal,
					clueTokens = clueTokens,
					strikes = strikes,
					playableSet = s.allIds.difference(trashSet).filter(id => id.rank <= s.maxRanks(id.suitIndex) && id.rank == s.playStacks(id.suitIndex) + 1),
					criticalSet = s.allIds.difference(trashSet).filter(id => s.discardStacks(id.suitIndex)(id.rank - 1).length == s.cardCount(id.toOrd) - 1),
					trashSet = trashSet
				)
		.pipe(init)
		.elim()
		.pipe: g =>
			ops.copyWith(g, GameUpdates(
				base = Some(g.state, g.meta, g.players, g.common)
			))

def takeTurn[G <: Game](rawAction: String, drawS: String = "")(game: G)(using ops: GameOps[G]) =
	val state = game.state
	val action = parseAction(state, rawAction)

	val draw = drawS match
		case "" => None
		case s => Some(state.expandShort(s))

	if action.playerIndex != state.currentPlayerIndex then
		throw new IllegalArgumentException(s"Expected '${state.names(state.currentPlayerIndex)}'s turn for action (${action.fmt(state)})!")

	game.withCatchup:
		_.handleAction(action)
		.pipe: g =>
			action match
				case PlayAction(_, _, _) | DiscardAction(_, _, _, _) =>
					draw match
						case Some(_) if state.cardsLeft == 0 =>
							throw new IllegalArgumentException(s"Cannot draw at 0 cards left")

						case None if action.playerIndex != state.ourPlayerIndex =>
							throw new IllegalArgumentException(s"Missing draw for ${state.names(action.playerIndex)}'s action $action")

						case Some(id) =>
							val Identity(suitIndex, rank) = id
							val count = state.baseCount(id.toOrd) + visibleFind(state, game.me, id).length

							if count + 1 > state.cardCount(id.toOrd) then
								throw new IllegalArgumentException(s"Found ${count + 1} copies of ${state.logId(id)}")
							g.handleAction(DrawAction(state.currentPlayerIndex, state.nextCardOrder, Some(id)))

						case None =>
							g.handleAction(DrawAction(state.currentPlayerIndex, state.nextCardOrder, None))
				case _ if draw.isDefined =>
					throw new IllegalArgumentException(s"Unexpected draw for action $rawAction")
				case _ => g
		.handleAction(TurnAction(state.turnCount, state.nextPlayerIndex(action.playerIndex)))

def strToClue(state: State, str: String) =
	if "12345".contains(str) then
		BaseClue(ClueKind.Rank, str.toInt)
	else
		val colour = state.variant.suits.indexWhere(s => Variant.stripName(s.name).toLowerCase() == str.toLowerCase())
		if colour == -1 then
			throw new IllegalArgumentException(s"Colour $str not found in [${state.variant.suits.mkString(",")}]")

		BaseClue(ClueKind.Colour, colour)

def parseAction(state: State, action: String) =
	val cluePattern = """(\w+) clues (\d|\w+) to (\w+)(?: \(slots? (\d(?:,\d)*)\))?""".r
	val playPattern = """(\w+) plays (\w\d)(?: \(slot (\d)\))?""".r
	val discardPattern = """(\w+) (discards|bombs) (\w\d)(?: \(slot (\d)\))?""".r

	def parsePlayer(str: String) =
		val index = state.names.indexOf(str)
		if index == -1 then
			throw new IllegalArgumentException(s"Player $str not found in [${state.names.mkString(",")}]")
		index

	action match
		case cluePattern(giverS, valueS, targetS, slotsS) if giverS != null && valueS != null && targetS != null =>
			if !state.canClue then
				throw new IllegalArgumentException(s"Tried to clue with 0 clue tokens")

			if giverS == targetS then
				throw new IllegalArgumentException(s"${giverS} cannot clue themselves!")

			val giver = parsePlayer(giverS)
			val target = parsePlayer(targetS)
			val clue = strToClue(state, valueS)

			if target != state.ourPlayerIndex then
				val orders = state.clueTouched(state.hands(target), clue)

				if orders.isEmpty then
					throw new IllegalArgumentException(s"No cards touched by clue ($valueS to $targetS)!")

				ClueAction(giver, target, orders, clue)
			else if slotsS == null then
				throw new IllegalArgumentException(s"Not enough arguments provided (clue to us) in $action, needs '(slot x)'")
			else
				val orders = slotsS.split(",").map(s => state.ourHand(s.toInt - 1))
				ClueAction(giver, target, orders.toSeq, clue)

		case playPattern(playerS, short, slotS) if playerS != null && short != null =>
			val playerIndex = parsePlayer(playerS)
			val id = state.expandShort(short)
			val Identity(suitIndex, rank) = id

			if playerIndex != state.ourPlayerIndex then
				val matching = state.hands(playerIndex).filter(state.deck(_).matches(id))

				matching match
					case Vector() =>
						throw new IllegalArgumentException(s"Unable to find $short to play in ${state.names(playerIndex)}'s hand")
					case Vector(order) =>
						// If slot provided, it must be correct
						if slotS != null then
							val slot = slotS.toInt
							if state.hands(playerIndex)(slot - 1) != order then
								throw new IllegalArgumentException(s"Identity $short not in slot $slotS")

						PlayAction(playerIndex, order, Some(id))
					case _ =>
						if slotS == null then
							throw new IllegalArgumentException(s"Not enough arguments provided (ambiguous identity) in $action, needs '(slot x)'")
						else
							val order = state.hands(playerIndex)(slotS.toInt - 1)
							if !state.deck(order).matches(id) then
								throw new IllegalArgumentException(s"Identity $short not in slot $slotS")
							PlayAction(playerIndex, order, Some(id))

			else if slotS == null then
				throw new IllegalArgumentException(s"Not enough arguments provided (play from us) in $action, needs '(slot x)'")
			else
				val order = state.hands(state.ourPlayerIndex)(slotS.toInt - 1)
				PlayAction(playerIndex, order, Some(id))

		case discardPattern(playerS, action, short, slotS) if playerS != null && short != null =>
			if state.clueTokens == 8 && action != "bombs" then
				throw new IllegalArgumentException(s"Tried to discard with 8 clue tokens")

			val playerIndex = parsePlayer(playerS)
			val id = state.expandShort(short)
			val Identity(suitIndex, rank) = id
			val failed = action == "bombs"

			if playerIndex != state.ourPlayerIndex then
				val matching = state.hands(playerIndex).filter(state.deck(_).matches(id))

				matching match
					case Vector() =>
						throw new IllegalArgumentException(s"Unable to find $short to discard in ${state.names(playerIndex)}'s hand")
					case Vector(order) =>
						// If slot provided, it must be correct
						if slotS != null then
							val slot = slotS.toInt
							if state.hands(playerIndex)(slot - 1) != order then
								throw new IllegalArgumentException(s"Identity $short not in slot $slotS")

						DiscardAction(playerIndex, order, Some(id), failed)
					case _ =>
						if slotS == null then
							throw new IllegalArgumentException(s"Not enough arguments provided (ambiguous identity) in $action, needs '(slot x)'")
						else
							val order = state.hands(playerIndex)(slotS.toInt - 1)
							if !state.deck(order).matches(id) then
								throw new IllegalArgumentException(s"Identity $short not in slot $slotS")
							DiscardAction(playerIndex, order, Some(id), failed)
			else if slotS == null then
				throw new IllegalArgumentException(s"Not enough arguments provided (discard from us) in $action, needs '(slot x)'")
			else
				val order = state.hands(state.ourPlayerIndex)(slotS.toInt - 1)
				DiscardAction(playerIndex, order, Some(id), failed)

		case _ =>
			throw new IllegalArgumentException(s"Invalid action: $action")

case class TestClue(
	kind: ClueKind,
	value: Int,
	giver: Player
):
	def toBase =
		BaseClue(kind, value)

def preClue[G <: Game](playerIndex: Player, slot: Int, clues: Seq[String])(game: G)(using ops: GameOps[G]) =
	val testClues = clues.map: clue =>
		val base = strToClue(game.state, clue)
		TestClue(base.kind, base.value, if playerIndex == Player.Alice then Player.Bob else Player.Alice)

	_preClue(playerIndex, slot, testClues)(game)

def _preClue[G <: Game](playerIndex: Player, slot: Int, clues: Seq[TestClue])(game: G)(using ops: GameOps[G]) =
	val state = game.state
	val order = state.hands(playerIndex.ordinal)(slot - 1)

	state.deck(order).id().foreach: id =>
		clues.find(c => !state.variant.idTouched(id, c.toBase)).foreach: nonTouchingClue =>
			throw new IllegalArgumentException(
				s"Clue ${nonTouchingClue.toBase.fmt(state, playerIndex.ordinal)} doesn't touch order $order!")

	val possibilities = IdentitySet.from:
		state.variant.allIds.filter: i =>
			clues.forall(c => state.variant.idTouched(i, c.toBase))

	ops.copyWith(game, GameUpdates(
		common = Some(game.common.withThought(order): t =>
			t.copy(
				inferred = possibilities.intersect(t.possible),
				possible = possibilities.intersect(t.possible)
			)
		),
		state = Some(state.copy(
			deck = state.deck.updated(order, state.deck(order).copy(
				clued = true,
				clues = clues.map(c => CardClue(c.kind, c.value, c.giver.ordinal, 0)).toList
			))
		))
	))

/**
* Pre-clues the slot with both colour and rank (only works for simple variants).
*/
def fullyKnown[G <: Game](playerIndex: Player, slot: Int, short: String)(game: G)(using ops: GameOps[G]) =
	val state = game.state
	val card = state.deck(state.hands(playerIndex.ordinal)(slot - 1))
	val id = state.expandShort(short)

	if card.id().exists(_ != id) then
		throw new IllegalArgumentException(
			s"${state.names(playerIndex.ordinal)}'s card at slot $slot is not ${state.logId(id)}! found ${state.logId(card.id().get)}")

	val giver = if playerIndex == Player.Alice then Player.Bob else Player.Alice

	val clues =
		if PRISM.matches(state.variant.suits(id.suitIndex).name) then
			Vector(
				TestClue(ClueKind.Rank, id.rank, giver),
				TestClue(ClueKind.Colour,((id.rank - 1) % state.variant.colourableSuits.length), giver)
			)
		else
			Vector(
				TestClue(ClueKind.Rank, id.rank, giver),
				TestClue(ClueKind.Colour, id.suitIndex, giver)
			)

	_preClue(playerIndex, slot, clues)(game)
