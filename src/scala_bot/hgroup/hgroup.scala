package scala_bot.hgroup

import cats.effect.IO

import scala_bot.basics._
import scala_bot.endgame.EndgameSolver
import scala_bot.lib.{FastBitSet, Frac}
import scala_bot.utils._
import scala_bot.logger.{Log, Logger, LogLevel}
import scala_bot.endgame.findRemainingIds

enum Positional:
	case Brown, Mud, Pink, TrashPush
	case Stale1(originalFocus: Int)

case class FocusResult(
	focus: Int,
	chop: Boolean = false,
	positional: Option[Positional] = None
)

enum StallInterp:
	case Stall5, Tempo, Locked, SaveLHS, FillIn, Clues8, Burn

enum DcStatus:
	case None, Scream, Shout, Generation

object Level:
	val Fix = 3
	val Sarcastic = 3
	val BasicCM = 4
	val IntermediateFinesses = 5
	val TempoClues = 6
	val LastResorts = 7
	val Endgame = 8
	val Stalling = 9
	val SpecialDiscards = 10
	val Bluffs = 11
	val Context = 12
	val IntermediateBluffs = 13
	val TrashMoves = 14

enum FStatus:
	/** The card may be part of an *Ambiguous Finesse* on the player. */
	case PossiblyAmbiguous(to: Int)
	/** The card may or may not be playing, according to the player. */
	case PossiblyOn(to: Int)
	/** The card must blind play to prove an unconfirmed *Trash Finesse* to the player. */
	case ProvingTrashTo(to: Int)

case class XConvData(
	/** This card may be a different identity than expected (e.g. if it ended up being *Layered*). */
	idUncertain: Boolean = false,
	fStatus: Seq[FStatus] = Nil,
	turnFinessed: Option[Int] = None,
	/** The valid identities of the card that were promised when it was finessed, if they exist. */
	finesseIds: Option[IdentitySet] = None
)

case class HGroup(
	tableID: Int,
	state: State,
	players: Vector[Player],
	common: Player,
	base: (State, Vector[ConvData], Vector[Player], Player),
	lastActions: Vector[Option[Action]],
	importantFinesse: Vector[Boolean],
	savedCtx: Vector[Option[ClueContext]],

	meta: Vector[ConvData] = Vector(),
	deckIds: Vector[Option[Identity]],
	future: Vector[IdentitySet],
	catchup: Boolean = false,
	notes: Map[Int, Note] = Map(),
	moveHistory: Vector[Interp] = Vector.empty,
	queuedCmds: List[(String, ujson.Value)] = Nil,
	nextInterp: Option[Interp] = None,
	noRecurse: Boolean = false,
	hypothetical: Boolean = false,
	rewindDepth: Int = 0,
	inProgress: Boolean = false,

	level: Int = 1,
	waiting: List[WaitingConnection] = Nil,
	stalled5: Boolean = false,
	clued1sOnChop: FastBitSet = FastBitSet.empty,
	dcStatus: DcStatus = DcStatus.None,
	dda: Option[Identity] = None,
	inEarlyGame: Boolean = true,
	stallInterp: Option[StallInterp] = None,
	xmeta: Vector[XConvData] = Vector(),

	allowFindOwn: Boolean = true,
	assumePlays: Boolean = true,
	mode2p: Boolean = false
) extends Game:
	val goodTouch = true
	val conv2pOn = mode2p && state.numPlayers == 2

	override def filterPlayables(player: Player, playerIndex: Int, orders: Seq[Int], assume: Boolean = true) =
		val unknown1s = orders.filter(this.unknown1)
		val next1 = this.next1(unknown1s)

		val possibleGDtargets = unknown1s.dropWhile(this.meta(_).status != CardStatus.GentlemansDiscard)

		lazy val missing1s = state.playStacks.zipWithIndex.collect:
			case (0, suitIndex) => Identity(suitIndex, 1)
		.filter(visibleFind(state, player, _, symmetric = true).forall(!state.deck(_).clued))

		orders.filter: o =>
			if this.meta(o).bluffed then
				true
			else
				val possibleFocusDupe =
					player.thoughts(o).id().isEmpty &&
					!unknown1s.contains(o) &&
					!this.knownAs(o, PINKISH) &&
					!meta(o).focused &&
					state.deck(o).clued &&
					state.hands(playerIndex).exists: o2 =>
						o2 != o &&
						meta(o2).focused &&
						player.thoughts(o).inferred == player.thoughts(o2).inferred &&
						state.deck(o).clues.forall(clue => state.deck(o2).clues.exists(_.isEq(clue)))

				// An older finesse exists which could be swapped with this identity
				val olderFinesseExists = state.hands(playerIndex).exists: o2 =>
					o2 != o &&
					xmeta(o2).idUncertain &&
					xmeta(o2).turnFinessed.exists(t2 => xmeta(o).turnFinessed.exists(_ > t2)) &&
					xmeta(o2).finesseIds.exists(ids => player.thoughts(o).id(infer = true).exists(ids.contains))

				val unrevealedHidden = waiting.find: wc =>
					!state.deck(o).clued &&
					!wc.symmetric && !wc.ambiguousSelf &&
					// This is part of a hidden (?) connection that is not currently revealed
					wc.connections.nonEmpty && {
						wc.currConn.hidden && wc.connections.tail.exists(_.order == o) ||
						wc.connections.tail.exists(c => c.order == o && c.hidden)
					}

				val ambiguous1 = unknown1s.nonEmpty && {
					possibleGDtargets.length > 1 &&
					unknown1s.length > state.playStacks.count(_ == 0) &&
					possibleGDtargets.length < unknown1s.length &&
					o != possibleGDtargets.head
				}

				val unordered1 =
					unknown1s.contains(o) &&
					!next1.contains(o) &&
					!possibleGDtargets.headOption.contains(o) &&{
						state.variant.pinkish ||
						this.level < Level.BasicCM ||
						state.playStacks.count(_ == 0) == 1 ||
						order1s(unknown1s).indexOf(o) >= missing1s.length
					}

				val potentialClandestine =
					val dependentConns = waiting.filter(w => !w.symmetric && w.connections.exists(_.order == o))
					dependentConns.nonEmpty && dependentConns.forall(this.potentialClandestineWc(playerIndex, o, _).isDefined)

				val knownSelfHesitation =
					val selfConns = waiting.filter(w => !w.symmetric && !w.matchesP { case r: RegularWC => r.selfPassback } && w.currConn.order == o && w.currConn.reacting == w.receiver)
					selfConns.nonEmpty && selfConns.forall: w1 =>
						waiting.exists: w2 =>
							w2.symmetric && !w2.ambiguousSelf &&
							w2.focus == w1.focus && w2.turn == w1.turn &&
							inBetween(state.numPlayers, w2.currConn.reacting, state.nextPlayerIndex(w1.receiver), w1.giver)

				// ((assume && !xmeta(o).fStatus.contains(FStatus.PossiblyOn(state.ourPlayerIndex))) || isDefinite(o)) &&
				(assume || isDefinite(o)) &&
				!possibleFocusDupe &&
				!olderFinesseExists &&
				unrevealedHidden.isEmpty &&
				!unordered1 &&
				!ambiguous1 &&
				(player.orderKp(this, o, excludeTrash = true) || (!potentialClandestine && !knownSelfHesitation))

	override def validArr(id: Identity, order: Int): Boolean =
		val playables = this.me.thinksPlayables(this, state.ourPlayerIndex)

		if this.meta(order).status == CardStatus.Sarcastic then
			this.me.thoughts(order).possibilities.contains(id)
		else if playables.contains(order) then
			state.isPlayable(id)
		else if this.isTouched(order) && !(if state.ourHand.contains(order) then this.me else this.common).thoughts(order).reset then
			val good = this.me.thoughts(order).infoLock.getOrElse(this.me.thoughts(order).possible).difference(state.trashSet)
			good.isEmpty || good.contains(id)
		else if !state.canClue && state.isCritical(id) && chop(state.ourPlayerIndex).contains(order) then
			false
		else if this.meta(order).status == CardStatus.PermissionToDiscard && state.isCritical(id) then
			false
		else
			true

	def withXMeta(order: Int)(f: XConvData => XConvData) =
		copy(xmeta = xmeta.updated(order, f(xmeta(order))))

	/** Marks DDA if the the next player could be double discarding. */
	def checkDDA(discarder: Int, id: Option[Identity]): HGroup =
		if level < Level.Stalling || state.numPlayers == 2 || id.forall(state.isBasicTrash) then
			if this.dda.isDefined then
				return copy(dda = None)
			else
				return this

		val nextPlayerIndex = state.nextPlayerIndex(discarder)

		val dda =
			state.isCritical(id.get) &&
			chop(nextPlayerIndex).exists: chop =>
				this.common.thoughts(chop).possible.contains(id.get) &&
				!visibleFind(state, this.common, id.get, infer = true).exists(this.isTouched)

		if dda then copy(dda = Some(id.get)) else this

	def isCM(order: Int) =
		meta(order).cm && !state.deck(order).clued

	def isDefinite(order: Int) =
		xmeta(order).fStatus.forall: f =>
			f != FStatus.PossiblyAmbiguous(state.ourPlayerIndex) &&
			f != FStatus.PossiblyOn(state.ourPlayerIndex)
		&&
		!waiting.exists: wc =>
			wc.symmetric &&
			wc.currConn.reacting != wc.receiver && (
				(wc.focus == order && wc.inferences.difference(state.playableSet).nonEmpty) ||
				(!common.orderKp(this, order) && waiting.exists: wc1 =>
					!wc1.symmetric &&
					wc1.focus == wc.focus &&
					wc1.turn == wc.turn &&
					wc1.currConn.order == order &&
					wc1.currConn.reacting == wc1.receiver)
			)

	def provingTrash(order: Int, giver: Int, observer: Option[Int] = None) =
		xmeta(order).fStatus.existsM:
			case FStatus.ProvingTrashTo(to) => to != giver && !observer.contains(to)

	def chop(playerIndex: Int) =
		state.hands(playerIndex).findLast: o =>
			!state.deck(o).clued && (
				meta(o).status == CardStatus.None ||
				meta(o).status == CardStatus.PermissionToDiscard ||
				((meta(o).status == CardStatus.Finessed || meta(o).bluffed) && !isDefinite(o))
			)
		// If no chop seems to exist on someone other than us and they have hidden finesses to play, return the last finessed card instead.
		.when(_.isEmpty && playerIndex != state.ourPlayerIndex && state.hands(playerIndex).exists(o => meta(o).status == CardStatus.Finessed && meta(o).hidden)): _ =>
			state.hands(playerIndex).findLast: o =>
				!state.deck(o).clued &&
				meta(o).status == CardStatus.Finessed

	/** Returns how far a card is from chop. A card on chop is 0-away. */
	def chopDistance(playerIndex: Int, order: Int) =
		chop(playerIndex) match
			case None =>
				throw new IllegalArgumentException(s"${state.names(playerIndex)} has no chop!")
			case Some(c) =>
				if order < c then
					throw new IllegalArgumentException(s"order $order is right of chop $c!")

				state.hands(playerIndex).count: o =>
					o < order && o >= c &&
					!state.deck(o).clued && {
						meta(o).status == CardStatus.None ||
						meta(o).status == CardStatus.PermissionToDiscard
					}

	def mustClue(playerIndex: Int) =
		val bob = state.nextPlayerIndex(playerIndex)

		state.canClue &&
		state.numPlayers > 2 &&
		!common.thinksLoaded(this, bob) &&
		chop(bob).flatMap(state.deck(_).id()).exists: id =>
			state.isCritical(id) || {
				(state.isPlayable(id) || (state.isUseful(id) && id.rank == 2)) &&
				visibleFind(state, this.me, id, infer = true, excludeOrder = chop(bob).get).isEmpty
			}

	def invalidFocus(giver: Int, clue: ClueLike, id: Identity, focusResult: FocusResult) =
		val FocusResult(focus, chop, positional) = focusResult

		val orangePlayClueAssumption =
			!chop &&
			state.variant.inverted &&
			state.variant.rainbowish &&
			clue.kind == ClueKind.Colour &&
			state.variant.colourableSuits(clue.value).inverted &&
			(state.variant.suits(id.suitIndex).rainbowish || state.variant.rankMods(id.rank).contains(VarMod.Rainbowish))

		state.isBasicTrash(id) ||
		(state.variant.pinkish && !positional.contains(Positional.Pink) && !positional.contains(Positional.TrashPush) && clue.kind == ClueKind.Rank && clue.value != id.rank) ||
		(!this.inEndgameState && state.variant.inverted && chop && state.isInverted(id) && state.isPlayable(id)) ||
		orangePlayClueAssumption ||
		visibleFind(state, common, id, infer = true, excludeOrder = focus).exists: o =>
			this.me.thoughts(o).matches(id) ||
			(this.me.thoughts(o).matches(id, assume = true) && this.me.thoughts(o).possible.contains(id))
		||
		common.links.existsM:
			case Link.Promised(_, i, target) => target != focus && id.matches(i)
		||
		waiting.exists: wc =>
			!wc.symmetric && !wc.ambiguousSelf && wc.receiver == giver &&
			common.thoughts(wc.focus).inferred.contains(id) &&
			wc.connections.exists: conn =>
				xmeta(conn.order).fStatus.contains(FStatus.PossiblyOn(giver))

	def findFinesse(playerIndex: Int, connected: FastBitSet = FastBitSet.empty, ignore: FastBitSet = FastBitSet.empty): Option[Int] =
		val order = state.hands(playerIndex).find: o =>
			val card = state.deck(o)
			val status = this.meta(o).status

			!card.clued &&
			!this.meta(o).cm &&
			!connected.contains(o) &&
			status != CardStatus.CalledToPlay &&
			status != CardStatus.Sarcastic &&
			status != CardStatus.GDInverted &&
			(status != CardStatus.Finessed || this.xmeta(o).fStatus.contains(FStatus.PossiblyOn(state.ourPlayerIndex)))

		order.filter(!ignore.contains(_))

	def findFinesseId(playerIndex: Int, id: Identity, connected: FastBitSet = FastBitSet.empty, ignore: FastBitSet = FastBitSet.empty, overrideLayer: Boolean = false): Option[Int] =
		val order = state.hands(playerIndex).find: o =>
			val card = state.deck(o)
			val status = this.meta(o).status

			!card.clued &&
			!connected.contains(o) &&
			status != CardStatus.CalledToPlay &&
			status != CardStatus.Sarcastic &&
			status != CardStatus.GDInverted && {
				if level < Level.IntermediateFinesses then
					status != CardStatus.Finessed || this.xmeta(o).fStatus.contains(FStatus.PossiblyOn(state.ourPlayerIndex))
				else
					(overrideLayer || !(status == CardStatus.Finessed && !this.xmeta(o).finesseIds.exists(_.contains(id))))
			}

		order.filter(!ignore.contains(_))

	def findGD(playerIndex: Int, connected: FastBitSet = FastBitSet.empty, ignore: FastBitSet = FastBitSet.empty): Option[Int] =
		val order = state.hands(playerIndex).find: o =>
			val card = state.deck(o)
			val status = this.meta(o).status

			!card.clued &&
			!connected.contains(o) &&
			(status != CardStatus.Finessed || this.xmeta(o).fStatus.contains(FStatus.PossiblyOn(state.ourPlayerIndex))) &&
			status != CardStatus.CalledToPlay &&
			status != CardStatus.GentlemansDiscard &&
			status != CardStatus.Sarcastic &&
			status != CardStatus.GDInverted

		order.filter(!ignore.contains(_))

	def unknown1(order: Int) =
		val clues = state.deck(order).clues

		!meta(order).trash &&
		meta(order).status != CardStatus.Finessed &&
		common.thoughts(order).possible.length > 1 &&
		clues.nonEmpty &&
		clues.forall(_.isEq(BaseClue(ClueKind.Rank, 1)))

	private def priority1(order: Int) =
		// play fresh 1s from a later turn before chop-focus on an earlier turn
		state.deck(order).clues.headOption.fold(Int.MaxValue): clue =>
			clue.turn * -1000 + {
				if clued1sOnChop.contains(order) then
					-100 - order
				else if meta(order).cm then
					100 - order
				else if state.inStartingHand(order) then
					order
				else
					-order
			}

	def next1(orders: Seq[Int]) =
		orders.minByOption(priority1)

	def order1s(orders: Seq[Int]) =
		orders.sortBy(priority1)

	def priority(orders: List[Int]) =
		val initial = (0 to 5).map(_ => Vector.empty[Int])
		orders.foldLeft(initial): (acc, o) =>
			val thought = this.me.thoughts(o)

			val inFinesse = this.isBlindPlaying(o)	// TODO: play link?
			lazy val unknownCM = isCM(o) &&
				!state.deck(o).clued &&
				thought.possible.difference(state.playableSet).nonEmpty

			def connecting(playerIndex: Int, id: Identity) =
				state.hands(playerIndex).exists: o =>
					id.next.exists: i =>
						this.me.thoughts(o).matches(i, infer = true)

			lazy val connectsTo = (0 until state.numPlayers).filter: playerIndex =>
				thought.possibilities.exists(i => connecting(playerIndex, i))

			val priorityIndex =
				if inFinesse then
					0
				else if unknownCM then
					// Don't blind play CM cards at 2 strikes
					if state.strikes == 2 then -1 else 5
				else if connectsTo.exists(_ != state.ourPlayerIndex) then
					1
				else if connectsTo.nonEmpty then
					2
				else if thought.possibilities.forall(_.rank == 5) then
					3
				else if thought.possibilities.length > 1 then
					4
				else
					5

			if priorityIndex == -1 then
				acc
			else
				(acc.updated(priorityIndex, acc(priorityIndex) :+ o))
		.pipe: ps =>
			// Speed-up clues first, then oldest finesse to newest
			ps.updated(0, ps(0).sortBy: o =>
				if this.isBlindPlaying(o) then
					-200 - o
				else if state.deck(o).clued then
					-100 - o
				else if meta(o).hidden then
					-o
				else
					o
			)
			// Lowest rank, then leftmost
			.updated(5, ps(5).sortBy: o =>
				this.me.thoughts(o).possibilities.map(_.rank).min * 100 - o
			)

	def determineFocus(prev: HGroup, action: ClueAction): FocusResult =
		val ClueAction(giver, receiver, orders, clue) = action
		val hand = state.hands(receiver)
		val chop = prev.chop(receiver)
		val newlyClued = orders.filter(!prev.state.deck(_).clued)

		val stale1 =
			prev.level >= Level.Context &&
			clue.isEq(ClueKind.Rank, 1) &&
			newlyClued.length > 1 &&
			newlyClued.forall(state.inStartingHand)

		lazy val tempo5 = orders.find: o =>
			val poss = common.thoughts(o).possible.intersect(state.variant.touchPossibilities(clue))

			prev.state.deck(o).clued &&
			!prev.common.hypoPlays.contains(o) &&
			poss.length == 1 &&
			state.isPlayable(poss.head) &&
			poss.head.rank == 5 &&
			state.hands(receiver).exists(o2 => o2 > o && prev.state.deck(o2).clues.exists(_.isEq(ClueKind.Rank, 5)))

		if chop.exists(orders.contains) then
			if isTrashClue(prev, this, action, chop.get) then
				if tempo5.isDefined then
					// Log.highlight(Console.CYAN, s"tempo focus inversion on ${tempo5.get}!")
					return FocusResult(tempo5.get)

				if this.level >= Level.TrashMoves && !tempo5.isDefined then
					val cluedGame = orders.foldLeft(prev): (a, o) =>
						a.withCard(o)(_.copy(clued = true))
					val tpFocus = cluedGame.chop(receiver)

					return tpFocus.fold(FocusResult(chop.get, chop = true)): focus =>
						// Log.highlight(Console.CYAN, s"trash push on ${state.logId(focus)} $focus")
						FocusResult(focus, positional = Some(Positional.TrashPush))

			if !stale1 then
				return FocusResult(chop.get, chop = true)

		val reclue = newlyClued.isEmpty

		val pinkChoiceTempo = clue.kind == ClueKind.Rank &&
			state.variant.pinkish &&
			reclue &&
			clue.value <= hand.length &&
			orders.contains(hand(clue.value - 1)) &&
			List(orders.max, hand(clue.value - 1)).forall: o =>
				this.common.thoughts(o).possible.forall: i =>
					state.variant.suits(i.suitIndex).pinkish ||
					state.variant.rankMods(i.rank).contains(VarMod.Pinkish)

		if pinkChoiceTempo then
			return FocusResult(hand(clue.value - 1), positional = Some(Positional.Pink))

		val brownTempo = clue.kind == ClueKind.Colour &&
			state.variant.colourableSuits(clue.value).name.contains("Brown") &&
			reclue

		if brownTempo then
			val sortedBrowns = orders.filter(o => prev.knownAs(o, "Brown".r.unanchored)).sorted

			if sortedBrowns.nonEmpty then
				val focus =
					if this.level >= Level.TempoClues then
						sortedBrowns.find(o => !prev.common.hypoPlays.contains(o))
							.getOrElse(sortedBrowns.head)
					else
						sortedBrowns.head

				return FocusResult(focus, positional = Some(Positional.Brown))

		if clue.isEq(ClueKind.Rank, 1) && newlyClued.length > 1 then
			// Custom implementation of ordered1s
			val next1 = newlyClued.minBy: o =>
				if chop.contains(o) then
					-999
				else if meta(o).cm then
					100 - o
				else if state.inStartingHand(o) then
					o
				else
					-o

			val skip = prev.common.thoughts(next1).inferred.forall: id =>
				id.rank != 1 ||
				prev.meta(next1).staleIds.contains(id) ||
				prev.state.trashSet.contains(id)

			if stale1 && skip then
				return FocusResult(newlyClued.max, positional = Some(Positional.Stale1(next1)))
			else
				return FocusResult(next1)

		val muddyCards = orders.filter: o =>
			val variant = state.variant

			// All possible ids are rainbowish
			this.common.thoughts(o).possible.forall: i =>
				variant.rankMods(i.rank).contains(VarMod.Rainbowish) ||
				variant.suits(i.suitIndex).rainbowish
			&& {
				// Rank-clued cards can't be muddy unless it's an omni card or rainbow-X
				!state.deck(o).clues.exists(_.kind == ClueKind.Rank) ||
				this.common.thoughts(o).possible.forall: i =>
					val suit = variant.suits(i.suitIndex)

					(suit.pinkish && suit.rainbowish) ||
					variant.rankMods(i.rank).contains(VarMod.Rainbowish)
			}
		.sortBy(o => -o)

		val mudClue = clue.kind == ClueKind.Colour &&
			(state.variant.muddy ||
				state.variant.suits.exists(s => s.pinkish && s.rainbowish) ||
				state.variant.rankMods.exists(_.contains(VarMod.Rainbowish))) &&
			reclue &&
			// Mud clues should only work if the leftmost (non-kt) card is muddy.
			muddyCards.contains(orders.maxIf(o => !prev.common.orderKt(prev, o), -1))

		if mudClue then
			val coloursAvailable = state.variant.colourableSuits.length
			val focusIndex = (clue.value - coloursAvailable + 6*muddyCards.length) % muddyCards.length
			// Log.info(s"mud clue! value ${clue.value} focusing index ${focusIndex} slot ${state.hands(target).indexOf(muddyCards(focusIndex)) + 1}")
			return FocusResult(muddyCards(focusIndex), positional = Some(Positional.Mud))

		val pinkStall5 =
			val valid = clue.isEq(BaseClue(ClueKind.Rank, 5)) &&
				state.variant.pinkish &&
				stallSeverity(prev, prev.common, giver) > 0

			if !valid then None else
				newlyClued.filterNot(prev.isCM).minOption

		if pinkStall5.isDefined then
			FocusResult(pinkStall5.get)

		else
			val sortedList = orders.sortBy(o => -o)
			val focus =
				sortedList.find(o => !prev.state.deck(o).clued && (prev.meta(o).status == CardStatus.None || prev.meta(o).status == CardStatus.PermissionToDiscard))
					.orElse(sortedList.find(prev.isCM))
					.when(_ => this.level >= Level.TempoClues):
						_.orElse(sortedList.find(o => !prev.common.hypoPlays.contains(o)))
					.orElse(sortedList.headOption)

			focus match
				case Some(order) => FocusResult(order)
				case None        => throw new Error("No focus found!")

	def earlyGameClue(giver: Int): Option[Clue] =
		if noRecurse || !inEarlyGame || !state.canClue || state.numPlayers == 2 then
			return None

		val allClues = for
			receiver <- (0 until state.numPlayers).view if receiver != giver
			clue   <- state.allValidClues(receiver)
		yield
			clue

		allClues.find: clue =>
			val action = Action.fromClue(state, clue, giver)
			val FocusResult(focus, chop, _) = determineFocus(this, action)
			val focusCard = state.deck(focus)

			meta(focus).status != CardStatus.Finessed &&
			meta(focus).status != CardStatus.CalledToPlay &&
			!focusCard.clued &&
			focusCard.id().exists(state.isUseful) && {
				val focusId = focusCard.id().get
				val hypo = this.copy(noRecurse = true, allowFindOwn = false).simulateAction(action)

				hypo.lastMove.matchesP:
					case Some(ClueInterp.Save) =>
						state.isCritical(focusId) || {
							giver == state.ourPlayerIndex &&	// we can only expect ourselves to give a 2 save
							focusId.rank == 2 &&
							visibleFind(state, this.players(giver), focusId, infer = true, excludeOrder = focus).isEmpty &&
							dupeResponsibility(this, focusId, action.receiver).contains(giver)
						}

					case Some(ClueInterp.Stall) =>
						hypo.stallInterp == Some(StallInterp.Stall5) &&
						!stalled5

					case Some(ClueInterp.Play) | Some(ClueInterp.PlayLooksSave) =>
						!(chop && state.isInverted(focusId)) && {
							val (badTouch, _, _) = badTouchResult(this, hypo, action)

							badTouch.isEmpty ||
							(chop && visibleFind(state, this.players(giver), focusId, infer = true, excludeOrder = focus).isEmpty)	// save principle
						}
			}

	def availableClue(giver: Int): Option[Clue] =
		if noRecurse || !state.canClue || state.numPlayers == 2 then
			return None

		val allClues = for
			receiver <- (0 until state.numPlayers).view if receiver != giver && receiver != state.lastPlayerIndex(giver)
			clue   <- state.allValidClues(receiver)
		yield
			clue

		allClues.find: clue =>
			val action = Action.fromClue(state, clue, giver)
			val FocusResult(focus, chop, _) = determineFocus(this, action)
			val focusCard = state.deck(focus)

			meta(focus).status != CardStatus.Finessed &&
			meta(focus).status != CardStatus.CalledToPlay &&
			!focusCard.clued &&
			focusCard.id().exists(state.isUseful) && {
				val focusId = focusCard.id().get
				val hypo = this.copy(noRecurse = true, allowFindOwn = false).simulateAction(action)

				hypo.lastMove.matchesP:
					case Some(ClueInterp.Save) =>
						state.isCritical(focusId) || {
							giver == state.ourPlayerIndex &&	// we can only expect ourselves to give a 2 save
							focusId.rank == 2 &&
							visibleFind(state, this.players(giver), focusId, infer = true, excludeOrder = focus).isEmpty &&
							dupeResponsibility(this, focusId, action.receiver).contains(giver)
						}

					case Some(ClueInterp.Stall) =>
						inEarlyGame &&
						hypo.stallInterp == Some(StallInterp.Stall5) &&
						!stalled5

					case Some(ClueInterp.Play) | Some(ClueInterp.PlayLooksSave) =>
						val (badTouch, _, _) = badTouchResult(this, hypo, action)
						badTouch.isEmpty ||
						(chop && visibleFind(state, this.players(giver), focusId, infer = true, excludeOrder = focus).isEmpty)	// save principle
			}

	def findDiscardable(playerIndex: Int) =
		state.hands(playerIndex).filter: o =>
			this.meta(o).status != CardStatus.Bluffed &&
			this.meta(o).status != CardStatus.MaybeBluffed &&
			this.meta(o).status != CardStatus.FMaybeBluffed &&
			!(this.meta(o).status == CardStatus.Finessed && (this.xmeta(o).idUncertain || this.xmeta(o).fStatus.contains(FStatus.PossiblyOn(playerIndex)))) && {
				this.me.orderTrash(this, o) || {
					this.isTouched(o) &&
					this.me.thoughts(o).inferred.forall: id =>
						visibleFind(state, this.me, id, excludeOrder = o).nonEmpty
					&&
					!(state.variant.pinkish && this.me.thoughts(o).id().isEmpty && this.me.thoughts(o).inferred.forall(_.rank == 1)) &&		// disallow GDs on unknown 1s in pinkish due to pink play lie
					!waiting.find(_.connections.exists(_.order == o)).exists(this.potentialClandestineWc(playerIndex, o, _).isDefined)
				}
			}
		.sortBy: o =>
			// Discard leftmost clued trash (largest order), then rightmost unclued trash (smallest order)
			if state.deck(o).clued then -o else o

	/** Returns a potential clandestine finesse that may alter the id of the card with the given order.
	  * @example See test "waits for a clandestine finesse to resolve".
	  */
	def potentialClandestineWc(playerIndex: Int, order: Int, containingWc: WaitingConnection) =
		waiting.find: wc =>
			wc != containingWc &&
			!wc.symmetric && !wc.ambiguousSelf &&
			wc.focus == containingWc.focus &&
			wc.receiver == playerIndex &&
			wc.currConn.matchesP:
				case f: FinesseConn => f.order != order && f.reacting != state.holderOf(wc.focus)

	def reinterpPlay(prev: HGroup, action: PlayAction | DiscardAction): Option[HGroup] =
		val (order, id) = action match
			case PlayAction(playerIndex, order, id) => (order, id)
			case DiscardAction(playerIndex, order, id, _) => (order, id)

		if id.isEmpty then
			return None

		val needsReplay =
			action.playerIndex == state.ourPlayerIndex &&
			prev.me.thoughts(order).possible.length > 1 &&
			future(order).length > 1

		Option.when(needsReplay) {
			copy(future = future.updated(order, IdentitySet.single(id.get)))
				.replay(state.deck(order).turnDrawn)
				.toOption
		}.flatten

	/** Removes the 'idUncertain' flag if no longer applicable. */
	def refreshUncertain =
		val uncertain = (order: Int) =>
			this.me.thoughts(order).possible.length > 1 &&
			// There's an older card in our hand that allows for a swap
			this.me.thoughts(order).inferred.exists: i =>
				state.ourHand.exists: o =>
					o < order && this.me.thoughts(o).possible.contains(i)

		val newlyCertains = state.ourHand.filter(o => xmeta(o).idUncertain && !uncertain(o))

		newlyCertains.foldLeft(this): (acc, o) =>
			acc.copy(xmeta = xmeta.updated(o, xmeta(o).copy(idUncertain = false)))

	def resetImportant(playerIndex: Int) =
		copy(
			importantFinesse = importantFinesse.updated(playerIndex, false),
			savedCtx = savedCtx.updated(playerIndex, None)
		)

	/** Returns whether a real waiting connection was lost, which usually indicates that a mistake occurred. */
	def wcLost(prev: HGroup, action: Action): Option[WaitingConnection] =
		prev.waiting.find: wc =>
			!wc.symmetric && !wc.ambiguousSelf &&
			!action.matchesP:
				case PlayAction(playerIndex, order, id) =>
					order == wc.currConn.order ||
					(id.exists(wc.currConn.ids.length == 1 && wc.currConn.ids.head.matches(_)))
			&&
			!this.waiting.exists(w => w.connections.forall(wc.connections.contains) && w.inferences == wc.inferences && w.turn == wc.turn)

	def importantAction(playerIndex: Int) =
		importantFinesse(playerIndex) || savedCtx(playerIndex).fold(false)(urgentSave)

	def writeExtraCMs(prev: HGroup, playerIndex: Int, dcOrder: Int) =
		prev.chop(playerIndex) match
			case Some(chop) if this.level >= Level.BasicCM && dcOrder > chop && !prev.state.deck(dcOrder).clued && prev.meta(dcOrder).status == CardStatus.None =>
				val dcIndex = prev.state.hands(playerIndex).indexOf(dcOrder)
				val chopIndex = prev.state.hands(playerIndex).indexOf(chop)
				val cms = prev.state.hands(playerIndex).slice(dcIndex + 1, chopIndex + 1)

				Log.info(s"writing extra chop moves on $cms!")
				cms.foldLeft(this)(_.withMeta(_)(_.copy(status = CardStatus.ChopMoved)))

			case _ => this

	/** Returns the card most likely to be playable, breaking ties by leftmost.
	  * If all cards are known unplayble, returns `None`.
	  */
	def anxietyPlay(player: Player, playerIndex: Int): Option[Int] =
		val hand = state.hands(playerIndex)
		val allPoss = hand.map: o =>
			// Must include symmetric ids that they are unsure about
			waiting.foldLeft(player.thoughts(o).possibilities): (acc, wc) =>
				if wc.symmetric && wc.receiver == playerIndex then
					wc.connections.find(_.order == o).fold(acc): conn =>
						acc.union(conn.ids)
				else
					acc

		val playableExists = allPoss.exists(_.intersect(state.playableSet).nonEmpty)

		Option.when(playableExists):
			val (_, index) = allPoss.zipWithIndex.maxBy: (poss, i) =>
				val percent =
					val playIds = poss.intersect(state.playableSet)

					if state.variant.inverted then
						val invertedChance = playIds.filter(state.isInverted).length.toDouble / poss.length
						val nonInvertedChance = playIds.filter(!state.isInverted(_)).length.toDouble / poss.length
						invertedChance.max(nonInvertedChance)
					else
						playIds.length.toDouble / poss.length
				percent * 1000 - i

			hand(index)

object HGroup:
	private def init(
		tableID: Int,
		state: State,
		inProgress: Boolean,
		t: (players: Vector[Player], common: Player),
		level: Int,
		mode2p: Boolean
	): HGroup =
	HGroup(
		tableID = tableID,
		state = state,
		players = t.players,
		common = t.common,
		base = (state, Vector(), t.players, t.common),
		deckIds = Vector.fill(state.variant.totalCards)(None),
		future = Vector.fill(state.variant.totalCards)(state.allIds),
		inProgress = inProgress,
		lastActions = Vector.fill(state.numPlayers)(None),
		importantFinesse = Vector.fill(state.numPlayers)(false),
		savedCtx = Vector.fill(state.numPlayers)(None),
		level = level,
		mode2p = mode2p
	)

	def apply(tableID: Int, state: State, inProgress: Boolean, level: Int, mode2p: Boolean) =
		init(tableID, state, inProgress, genPlayers(state), level, mode2p)

	given GameOps[HGroup] with
		def copyWith(game: HGroup, updates: GameUpdates) =
			val meta = updates.meta.getOrElse(game.meta)

			val newXMeta =
				if meta.length > game.xmeta.length + 1 then
					throw new Error("meta grew twice!")
				else if meta.length == game.xmeta.length + 1 then
					game.xmeta :+ XConvData()
				else
					game.xmeta

			game.copy(
				tableID = updates.tableID.getOrElse(game.tableID),
				state = updates.state.getOrElse(game.state),
				players = updates.players.getOrElse(game.players),
				common = updates.common.getOrElse(game.common),
				base = updates.base.getOrElse(game.base),
				meta = meta,
				deckIds = updates.deckIds.getOrElse(game.deckIds),
				catchup = updates.catchup.getOrElse(game.catchup),
				notes = updates.notes.getOrElse(game.notes),
				lastActions = updates.lastActions.getOrElse(game.lastActions),
				moveHistory = updates.moveHistory.getOrElse(game.moveHistory),
				queuedCmds = updates.queuedCmds.getOrElse(game.queuedCmds),
				nextInterp = updates.nextInterp.getOrElse(game.nextInterp),
				rewindDepth = updates.rewindDepth.getOrElse(game.rewindDepth),
				inProgress = updates.inProgress.getOrElse(game.inProgress),
				noRecurse = updates.noRecurse.getOrElse(game.noRecurse),
				hypothetical = updates.hypothetical.getOrElse(game.hypothetical),

				xmeta = newXMeta
			)

		def withThought(game: HGroup, order: Int)(f: Thought => Thought) =
			game.copy(common = game.common.withThought(order)(f))

		def withState(game: HGroup)(f: State => State) =
			game.copy(state = f(game.state))

		def withId(game: HGroup, order: Int, id: Identity) =
			val deck = game.state.deck

			game.copy(
				state = game.state.copy(deck =
					deck.updated(order, deck(order).copy(identity = Some(id)))
				),
				deckIds = game.deckIds.updated(order, Some(id))
			)

		def blank(game: HGroup, keepDeck: Boolean) =
			HGroup(
				tableID = game.tableID,
				state = game.base._1,
				meta = game.base._2,
				players = game.base._3,
				common = game.base._4,
				base = game.base,
				inProgress = game.inProgress,

				level = game.level,
				deckIds = if keepDeck then game.deckIds else Vector.fill(game.state.variant.totalCards)(None),
				future = if keepDeck then game.future else Vector.fill(game.state.variant.totalCards)(game.state.allIds),
				lastActions = Vector.fill(game.state.numPlayers)(None),
				importantFinesse = Vector.fill(game.state.numPlayers)(false),
				savedCtx = Vector.fill(game.state.numPlayers)(None),
				xmeta = Vector.fill(game.base._2.length)(XConvData()),

				mode2p = game.mode2p
			)

		def interpretClue(prev: HGroup, game: HGroup, action: ClueAction): HGroup =
			val updatedGame = game.refreshUncertain.elim()

			checkRevealLayer(prev, updatedGame, action).getOrElse:
				val pre = refreshWCs(prev, updatedGame, action, beforeClueInterp = true)
					.resetImportant(action.playerIndex)

				val lostWc = if game.allowFindOwn then None else pre.wcLost(prev, action)

				lostWc match
					case Some(wc) =>
						Log.warn(s"removed wc ${game.state.logConns(wc.connections, wc.inferences)}! mistake")
						pre.withMove(ClueInterp.Mistake)
					case None =>
						val interpreted = interpClue(ClueContext(prev, pre, action))
						val updatedPre = pre.copy(importantFinesse = interpreted.importantFinesse, savedCtx = interpreted.savedCtx)
							.withMove(interpreted.lastMove.get)

						refreshWCs(prev, updatedPre, action)
							.cond(_.waiting.count(wc => !wc.symmetric && !wc.ambiguousSelf) < pre.waiting.count(wc => !wc.symmetric && !wc.ambiguousSelf) && !game.noRecurse) { g =>
								if g.hypothetical && action.giver == game.state.ourPlayerIndex then
									Log.warn("lost wc! mistake")
									g.withMove(ClueInterp.Mistake, overwrite = true)
								else
									Log.highlight(Console.GREEN, "----- REINTERPRETING CLUE -----")
									val res = interpClue(ClueContext(prev, g.copy(moveHistory = g.moveHistory.dropRight(1)), action))
									Log.highlight(Console.GREEN, "----- DONE REINTERPRETING -----")
									res
							} {
								_ =>
									Log.highlight(Console.GREEN, s"refreshing interpreted!")
									refreshWCs(prev, interpreted, action)
							}
							.pipe: g =>
								g.copy(
									dcStatus = DcStatus.None,
									dda = None,
									stallInterp = if g.lastMove == Some(ClueInterp.Stall) then g.stallInterp else None
								)
			.elim()
			.when(g => unacceptableClue(prev, g, action)): g =>
				g.withMove(ClueInterp.Mistake, overwrite = true)

		def interpretDiscard(prev: HGroup, game: HGroup, action: DiscardAction): HGroup =
			val DiscardAction(playerIndex, order, id, failed) = action
			val state = game.state

			val updatedGame = game.refreshUncertain.elim()
			val inverted = id.exists(state.isInverted)

			val reinterp = failed ||
				prev.common.thoughts(order).possibilities.forall(state.isInverted) ||
				// An orange card discarded where a gentleman's discard promised another card: it was a layer
				(prev.meta(order).status == CardStatus.GentlemansDiscard && inverted)
			val reinterpGame = if reinterp then updatedGame.reinterpPlay(prev, action) else None

			if reinterpGame.isDefined then
				return reinterpGame.get

			val refreshedGame = refreshWCs(prev, updatedGame, action)
				.resetImportant(action.playerIndex)

			val ctx = DiscardContext(prev, refreshedGame, action)

			interpretBombOcm(ctx)
			.orElse(interpretUsefulDcH(ctx))
			.orElse(interpretSdcm(ctx))
			.orElse(interpretPosDc(ctx))
			.getOrElse:
				refreshedGame.when(g => id.exists(i => !failed ^ g.state.isInverted(i))): g =>
					g.writeExtraCMs(prev, playerIndex, order)
				.copy(dcStatus = DcStatus.None)
				.checkDDA(playerIndex, id)
				.withMove(DiscardInterp.None)
			.pipe: g =>
				if g.inEarlyGame then
					// Bombing an inverted card on chop ends early game
					val endEarlyGame = (!failed || (prev.chop(playerIndex).contains(order) && inverted)) &&
						!state.deck(order).clued && {
							game.meta(order).status == CardStatus.None ||
							game.meta(order).status == CardStatus.PermissionToDiscard ||
							game.meta(order).status == CardStatus.ChopMoved
						}

					// Write staleness if ending early game
					val writeStaleness = endEarlyGame &&
						g.level >= Level.Context &&
						prev.state.canClue

					g.when(_ => writeStaleness): g =>
						g.state.hands.zipWithIndex.foldLeft(g) { case (acc, (hand, index)) =>
							if index == playerIndex then
								// The discarder may still have useful cards
								acc
							else
								hand.foldLeft(acc): (a, order) =>
									a.withMeta(order): m =>
										m.copy(staleIds = m.staleIds.union(g.state.playableSet))
					}
					.copy(inEarlyGame = !endEarlyGame)
				else
					// Whether cluing 1 to the discarder was blocked by this card
					val blocked = id.exists(i => i.rank == 1 || state.variant.suits(i.suitIndex).pinkish)

					g.when(_.level >= Level.Context && !failed && !prev.state.deck(order).clued && blocked && prev.meta(order).staleIds.nonEmpty): g =>
						// Discarding a stale 1/pink card means it could have blocked a 1 clue during early game
						val clearedStale = prev.meta(order).staleIds
						g.state.hands(playerIndex).foldLeft(g): (a, o) =>
							a.withMeta(o): m =>
								m.copy(staleIds = m.staleIds.difference(clearedStale))
			.elim()

		def interpretPlay(prev: HGroup, game: HGroup, action: PlayAction): HGroup =
			val PlayAction(playerIndex, order, id) = action
			val isInverted = id.exists(i => game.state.variant.suits(i.suitIndex).inverted)

			val updatedGame = game.refreshUncertain

			updatedGame.reinterpPlay(prev, action).getOrElse:
				val pre = refreshWCs(prev, updatedGame, action)

				val lostWc = if game.allowFindOwn then None else pre.wcLost(prev, action)

				lostWc match
					case Some(wc) =>
						Log.warn(s"removed wc ${game.state.logConns(wc.connections, wc.inferences)}! mistake")
						pre.withMove(PlayInterp.Mistake)
					case None =>
						pre.resetImportant(playerIndex).pipe: g =>
							if isInverted && prev.chop(playerIndex).contains(order) then
								val ctx = DiscardContext(prev, g, DiscardAction(playerIndex, order, id, failed = false))

								interpretSdcm(ctx)
								.orElse(interpretPosDc(ctx))
								.getOrElse(g.withMove(PlayInterp.None))
							else
								checkOcm(prev, action) match
									case None =>
										g.withMove(PlayInterp.None)
									case Some(orders) =>
										val chop = orders.min
										val mistake = game.state.deck(chop).id().exists: id =>
											game.state.isBasicTrash(id) || id.rank == 1

										if mistake then
											Log.warn("bad ocm!")

										performCM(g, orders).withMove:
											if mistake then PlayInterp.Mistake else PlayInterp.OrderCM
						.copy(
							dcStatus = DcStatus.None,
							dda = None
						)
			.when(_ => isInverted):
				_.writeExtraCMs(prev, playerIndex, order)
			.when(_.inEarlyGame): g =>
				// Dragging an inverted card to the discard stacks ends early game even if it plays
				val endEarlyGame =
					prev.chop(playerIndex).contains(order) &&
					isInverted &&
					!game.state.deck(order).clued && {
						game.meta(order).status == CardStatus.None ||
						game.meta(order).status == CardStatus.PermissionToDiscard
					}

				g.when(_.level >= Level.Context && prev.state.canClue && isInverted): _ =>
					// o1 would've blocked a 1 clue to the discarder, but everyone else is stale
					g.state.hands.zipWithIndex.foldLeft(g) { case (acc, (hand, index)) =>
						if index == playerIndex then
							acc
						else
							hand.foldLeft(acc): (a, order) =>
								a.withMeta(order): m =>
									m.copy(staleIds = m.staleIds.union(g.state.playableSet))
					}
				.copy(inEarlyGame = !endEarlyGame)
			.elim()

		def takeAction(game: HGroup): IO[PerformAction] =
			val (state, me) = (game.state, game.me)

			Log.info(s"ptd? ${game.chop(state.ourPlayerIndex).map(game.meta(_).status)}")

			val solveEndgame =
				if state.cardsLeft <= 3 || (state.remScore <= state.variant.suits.length + 1 && state.pace + state.cardsLeft <= 7) then
					IO.blocking:
						Log.highlight(Console.MAGENTA, "trying to solve endgame...")

						EndgameSolver(monteCarlo = true).solve(game) match
							case Left(err) =>
								Log.info(s"couldn't solve endgame: $err")
								None
							case Right((perform, winrate, _)) =>
								if winrate < Frac(1, 100) then
									Log.info(s"winrate below 1% (${winrate.toString}), skipping")
									None
								else
									Log.info(s"endgame solved!")
									Some(perform)
				else
					IO.pure(None)

			solveEndgame.flatMap: solved =>
				solved.map(IO.pure).getOrElse:
					IO.blocking:
						val discardOrders =
							val discardable = game.findDiscardable(state.ourPlayerIndex)

							if game.level < Level.Endgame || !game.inEndgameState then
								val (clued, unclued) = discardable.partition(state.deck(_).clued)
								if clued.nonEmpty then
									unclued.minOption.fold(clued)(clued :+ _)
								else
									unclued.minOption.fold(Vector.empty)(Vector(_))
							else
								discardable

						val playableOrders = me.thinksPlayables(game, state.ourPlayerIndex)

						Log.info(s"playables $playableOrders")
						Log.info(s"discardable $discardOrders")

						val urgent = playableOrders.find(game.meta(_).bluffed)

						if urgent.isDefined then
							Log.info(s"urgent bluffed play! ${urgent.get}")
							PerformAction.tryPlay(game, urgent.get)
						else
							val allClues =
								for
									receiver <- (0 until state.numPlayers) if state.canClue && receiver != state.ourPlayerIndex
									clue     <- state.allValidClues(receiver)
								yield
									val perform = PerformAction.fromClue(clue)
									val action = perform.toAction(state, state.ourPlayerIndex)
									val value = evalAction(game, action)
									(perform, action, value)

							val allPlays = playableOrders.map: o =>
								val action = PlayAction(state.ourPlayerIndex, o, me.thoughts(o).id(infer = true))
								val value = evalAction(game, action)
								(PerformAction.tryPlay(game, o), action, value)

							val cantDiscard =
								state.clueTokens == 8 ||
								(state.pace == 0 && (allClues.exists(_._3 > 0) || allPlays.nonEmpty))

							Log.highlight(Console.YELLOW, s"can discard: ${!cantDiscard}")

							val allDiscards = if cantDiscard then Vector.empty else discardOrders.map: o =>
								val action = DiscardAction(state.ourPlayerIndex, o, me.thoughts(o).id(infer = true))
								val value = evalAction(game, action)
								(PerformAction.tryDiscard(game, o), action, value)

							val screamAt1Clue = state.clueTokens == 1 && valid1ClueScream(game, state.nextPlayerIndex(state.ourPlayerIndex))
							val noKtToDiscard = allDiscards.forall((_, action, value) => !me.orderTrash(game, action.order) || value == -100)

							val chop = game.chop(state.ourPlayerIndex)

							val inDDA = chop.exists: c =>
								game.dda.exists: id =>
									game.me.thoughts(c).possible.contains(id) &&
									visibleFind(state, game.me, id, infer = true).isEmpty

							val canDiscardChop =
								chop.isDefined &&
								!cantDiscard &&
								game.dcStatus == DcStatus.None &&
								!me.thinksLocked(game, state.ourPlayerIndex) &&
								{
									((!state.canClue || allPlays.isEmpty) && noKtToDiscard) ||
									state.clueTokens == 0 ||
									screamAt1Clue
								} &&
								{
									screamAt1Clue ||
									game.earlyGameClue(state.ourPlayerIndex).fold(true): clue =>
										Log.highlight(Console.YELLOW,s"must clue in early game! (found ${clue.fmt(state)})")
										false
								}

							Log.highlight(Console.YELLOW, s"can discard chop: ${canDiscardChop}")

							val allActions = allClues.concat(allPlays)
								.when(_ => !cantDiscard):
									_ ++ allDiscards
								.when(_ => canDiscardChop): as =>
									val action = DiscardAction(state.ourPlayerIndex, chop.get, None, false)
									// Penalize discarding in DDA by 13: exceeds non-critical losses (e.g. -10 pace, -6 per 2)
									// while staying below a critical loss (-15 - scoreLoss in evalState) so we still discard
									// when every alternative loses a critical or is a mistake.
									val value = evalAction(game, action) - (if inDDA then 13 else 0)
									as :+ (PerformAction.tryDiscard(game, chop.get), action, value)

							if allActions.isEmpty then
								val anxietyPlay = game.anxietyPlay(me, state.ourPlayerIndex)

								if game.level >= Level.Stalling && anxietyPlay.isDefined then
									Log.info("anxiety play!")
									if me.thoughts(anxietyPlay.get).inferred.intersect(state.playableSet).forall(state.isInverted) then
										PerformAction.Discard(anxietyPlay.get)
									else
										PerformAction.Play(anxietyPlay.get)
								else if state.clueTokens == 8 then
									Log.error("No actions available at 8 clues! Playing slot 1")
									PerformAction.Play(state.ourHand.head)
								else
									PerformAction.Discard(me.lockedDiscard(state, state.ourPlayerIndex))
							else
								val (bestPerform, _, bestValue) = allActions.maxBy(_._3)

								if bestValue <= -100 then
									// Everything is a mistake, perfer cluing 5 if possible
									val clue5 = allClues.find:
										case (_, c: ClueAction, _) if c.clue.isEq(ClueKind.Rank, 5) => true
										case _ => false

									clue5.fold(bestPerform)(_._1)
								else
									bestPerform

		def updateTurn(game: HGroup, action: TurnAction) =
			val currentPlayerIndex = action.currentPlayerIndex

			game.chop(currentPlayerIndex).fold(game): chop =>
				val hasPtd =
					game.state.clueTokens < 8 &&
					game.dcStatus == DcStatus.None &&
					game.meta(chop).status != CardStatus.PermissionToDiscard &&
					!game.common.thinksLoaded(game, currentPlayerIndex) &&
					!game.common.thinksLocked(game, currentPlayerIndex) &&
					game.availableClue(currentPlayerIndex).isEmpty

				if hasPtd then
					Log.info(s"writing ptd on ${game.state.names(currentPlayerIndex)}")
					game.withMeta(chop)(_.copy(status = CardStatus.PermissionToDiscard))
				else
					game

		override def cleanHypo(game: HGroup) =
			game.waiting.foldLeft(game): (acc, wc) =>
				if !wc.symmetric then acc else
					revert(acc, wc.focus, wc.inferences.toList).pipe: g =>
						g.copy(
							players = g.players.map:
								_.withThought(wc.focus)(t => t.copy(inferred = t.inferred.difference(wc.inferences)))
						)

		override def refreshAfterPlay(prev: HGroup, game: HGroup, action: PlayAction) =
			refreshWCs(prev, game, action, elim = false, hypo = Some(-1))

		def findAllClues(game: HGroup, giver: Int) =
			val state = game.state

			val level = Logger.level
			Logger.setLevel(LogLevel.Off)

			def clueValue(clue: Clue): Double =
				val orders = state.clueTouched(state.hands(clue.receiver), clue)
				val action = ClueAction(giver, clue.receiver, orders, clue.base)

				Log.highlight(Console.GREEN, s"===== Predicting value for ${clue.fmt(state)} =====")
				val hypoGame = game.simulate(action)

				if hypoGame.lastMove == Some(ClueInterp.Mistake) then
					return -100

				val result = getResult(game, hypoGame, action)

				if result > -11 then
					val (blindPlays, playables) = playablesResult(game, hypoGame)
					if blindPlays.nonEmpty || playables.nonEmpty then
						result.max(-1)
					else
						result
				else
					result

			val allClues = (0 until state.numPlayers)
				.filter(_ != giver)
				.flatMap(state.allValidClues)
				.partition: clue =>
					val orders = state.clueTouched(state.hands(clue.receiver), clue)
					orders.exists: o =>
						state.deck(o).id().exists(state.isUseful)
				.pipe: (useful, useless) =>
					if useful.isEmpty then
						val validClue = useless.find(clueValue(_) > -11)

						validClue.map(PerformAction.fromClue).toList
					else
						useful.map(clue => (clue, clueValue(clue)))
							.partition((_, value) => value > -2)
							.pipe: (better, worse) =>
								if better.isEmpty then
									worse.filter(_._2 > -11)
										.maxByOption(_._2)
										.orElse:
											useless.find(clueValue(_) > -11).map((_, 0.0))
										.toList

								else
									better.sortBy((_, value) => -value)
							// .tap: clues =>
							// 	for (clue, value) <- clues do
							// 		Log.info(s"clue ${clue.fmt(state)} $value")
							.map((clue, _) => PerformAction.fromClue(clue))

			Logger.setLevel(level)
			allClues

		def findAllDiscards(game: HGroup, playerIndex: Int) =
			val state = game.state
			val expectedDc = game.findDiscardable(playerIndex).headOption
				.orElse(game.chop(playerIndex))
				.getOrElse(game.players(playerIndex).lockedDiscard(state, playerIndex))

			if game.level >= Level.Endgame && game.inEndgameState then
				val expected = PerformAction.tryDiscard(game, expectedDc)
				val positionals = state.hands(playerIndex).filter: o =>
					val index = state.hands(playerIndex).indexOf(o)

					val trashable = game.players(playerIndex).orderTrash(game, o) || {
						// The player has the last 5 and can see a 4 in someone else's hand
						state.remScore == 2 &&
						(0 until state.variant.suits.length).exists: suitIndex =>
							state.playStacks(suitIndex) == 3 &&
							visibleFind(state, game.players(playerIndex), Identity(suitIndex, 4)).count(state.holderOf(_) != playerIndex) == 1 &&
							state.hands(playerIndex).exists: o2 =>
								o2 != o &&
								game.players(playerIndex).thoughts(o2).matches(Identity(suitIndex, 5), infer = true)
					}

					trashable &&
					state.hands.zipWithIndex.exists: (hand, i) =>
						i != playerIndex &&
						hand.lift(index).exists: o2 =>
							!game.common.hypoPlays.contains(o2) &&
							state.deck(o2).id().exists: id =>
								state.isUseful(id) &&
								connectableSimple(game, game.players(playerIndex), state.nextPlayerIndex(playerIndex), i, Some(id)).nonEmpty
				.flatMap(o => Seq(PerformAction.tryDiscard(game, o), PerformAction.tryPlay(game, o)))

				if positionals.contains(expected) then positionals else positionals :+ expected
			else
				Seq(PerformAction.tryDiscard(game, expectedDc))

		def evalAction(game: HGroup, action: Action): Double =
			_evalAction(game, action)

		override def preferEndgameClue(game: HGroup): Boolean =
			val state = game.state
			val nextPlayerIndex = state.nextPlayerIndex(state.ourPlayerIndex)

			val saveBob =
				!game.players(nextPlayerIndex).thinksLoaded(game, nextPlayerIndex) &&
				game.chop(nextPlayerIndex).exists: o =>
					state.deck(o).id().exists(state.isCritical)

			val clueLastCard =
				state.cardsLeft == 1 &&
				state.heldOrders.exists: o =>
					val holder = state.holderOf(o)

					// Someone else is holding a focusable, useful card that they don't know about
					holder != state.ourPlayerIndex &&
					state.deck(o).id().exists(state.isUseful) &&
					game.players(holder).thoughts(o).id(infer = true).isEmpty &&
					state.allValidClues(holder).exists: clue =>
						game.determineFocus(game, Action.fromClue(state, clue, state.ourPlayerIndex)).focus == o

			saveBob || clueLastCard

		override def preferEndgameDiscard(game: HGroup, playerIndex: Int): Boolean =
			val state = game.state

			def uncluable(holder: Int, order: Int) =
				state.allValidClues(holder).forall: clue =>
					game.determineFocus(game, Action.fromClue(game.state, clue, playerIndex)).focus != order

			// We know where all the remaining useful cards are
			if findRemainingIds(game)._1.forall((id, _) => !state.isUseful(id)) then
				// All playable cards are unknown and blocked from being focused
				val noCluePossible = state.playableSet.forall: id =>
					val order = visibleFind(state, game.me, id).head
					val holder = state.holderOf(order)

					holder != playerIndex && !game.common.hypoPlays.contains(order) && uncluable(state.holderOf(order), order)

				if noCluePossible then
					return true

			if state.remScore > 2 then
				return false

			// Remaining score can be 2 if the player knows about their own 5
			if state.remScore == 2 then
				val order5s = state.hands(playerIndex).count:
					game.players(playerIndex).thoughts(_).id(infer = true).exists(_.rank == 5)

				if order5s != 1 then
					return false

			// Look for the remaining card in everyone else's hand
			val remaining = state.hands.zipWithIndex.findSome: (hand, holder) =>
				if holder == playerIndex then None else
					val usefulOrder = hand.find(state.deck(_).id().exists(state.isUseful))
					usefulOrder.map((holder, _))

			// Prefer discarding when no clue can focus the remaining card, or there is no remaining card visible.
			remaining.forall: (holder, order) =>
				uncluable(holder, order)

		override def injectReplay(orig: HGroup, hypo: HGroup): HGroup =
			hypo.copy(
				allowFindOwn = orig.allowFindOwn,
				hypothetical = orig.hypothetical
			)

	def atLevel(level: Int, mode2p: Boolean = false) =
		(tableID: Int, state: State, inProgress: Boolean) =>
			HGroup(tableID, state, inProgress, level, mode2p)
