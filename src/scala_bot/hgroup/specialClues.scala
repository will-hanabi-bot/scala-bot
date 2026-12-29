package scala_bot.hgroup

import scala_bot.basics._
import scala_bot.lib.FastBitSet

import scala_bot.utils._
import scala_bot.logger.Log

import SpecialClueResult._

def isIntermediateBluffTarget(prev: HGroup, game: HGroup, action: ClueAction, id: Identity, focus: Int): Boolean =
	val state = game.state
	val clue = action.clue

	game.level >= Level.IntermediateBluffs && (
		id.rank == 3 ||
		(clue.kind == ClueKind.Colour && !prev.state.deck(focus).clued && id.rank != 5 && state.isCritical(id))
	)

def validFillInBluff(prev: HGroup, game: HGroup, focus: Int): Boolean =
	game.conv2pOn &&
	prev.isSaved(focus) &&
	!prev.common.hypoPlays.contains(focus) &&
	game.common.thoughts(focus).id().exists: id =>
		prev.common.hypoStacks(id.suitIndex) + 1 < id.rank

def validBluff(game: HGroup, action: ClueAction, blind: Identity, reacting: Int, connected: FastBitSet, symmetric: Boolean = false) =
	val state = game.state
	val ClueAction(giver, receiver, _, clue) = action
	val focus = connected.head

	lazy val disconnect = symmetric ||
		(if clue.kind == ClueKind.Rank then
			clue.value != blind.rank + 1 ||
			blind.next.forall(!game.common.thoughts(focus).possible.contains(_))
		else
			!game.common.thoughts(focus).possible.exists(i => i.suitIndex == blind.suitIndex && i.rank > blind.rank))

	def canIgnorePossiblyOn(o: Int): Boolean =
		giver != state.ourPlayerIndex &&
		game.xmeta(o).fStatus.contains(FStatus.PossiblyOn(state.ourPlayerIndex)) &&
		!game.xmeta(o).fStatus.contains(FStatus.PossiblyOn(giver)) && {
			val wcsUsingO = game.waiting.filter(wc => !wc.symmetric && !wc.ambiguousSelf && wc.connections.exists(_.order == o))
			wcsUsingO.nonEmpty && wcsUsingO.groupBy(_.focus).forall: (oldFocus, wcs) =>
				val finesseInfs = wcs.foldLeft(IdentitySet.empty)((a, wc) => a.union(wc.inferences))
				val nonFinesseInfs = game.common.thoughts(oldFocus).inferred.difference(finesseInfs)
				// If oldFocus would be the same identity as blind, giver wouldn't bluff blind (duplicating oldFocus).
				nonFinesseInfs.difference(blind).nonEmpty
		}

	val interferes = state.hands(reacting).find: o =>
		// game.players(reacting).thoughts(o).possible.contains(truth) &&	// any f/gd should block a bluff
		(game.isBlindPlaying(o) && !canIgnorePossiblyOn(o)) ||
		game.meta(o).status == CardStatus.GentlemansDiscard

	game.level >= Level.Bluffs &&
	state.nextPlayerIndex(giver) == reacting &&
	connected.size == 1 &&
	disconnect &&
	(game.conv2pOn || !(clue.kind == ClueKind.Colour && reacting == receiver)) &&	// not self-colour bluff
	interferes.isEmpty

/** Returns whether the colour clue could be a save on the given identity. */
def colourSave(prev: HGroup, action: ClueAction, id: Identity, focus: Int): Boolean =
	val state = prev.state
	val ClueAction(giver, receiver, orders, clue) = action
	val hand = state.hands(receiver)
	val Identity(suitIndex, rank) = id

	val thought = prev.common.thoughts(focus)
	val suit = state.variant.suits(suitIndex)

	if !state.variant.cardTouched(id, clue) || !thought.possible.contains(id) || state.isBasicTrash(id) || state.isPlayable(id) then
		return false

	// Flush clue in 2p
	if prev.conv2pOn && orders.contains(hand.head) && hand.forall(o => o == hand.head || prev.isSaved(o)) && !prev.isSaved(hand.head) then
		return false

	if rank == 5 && suit.name != "Black" && !suit.brownish then
		return false

	if state.variant.rankMods(rank).contains(VarMod.Critical) then
		return false

	if suit.name == "Black" && (rank == 2 || rank == 5) then
		// Newly touched or fill-in cards
		val fillIns = orders.count: o =>
			!state.deck(o).clued ||
			prev.common.thoughts(o).possible.exists(!state.variant.idTouched(_, clue))

		// Trash that would be picked up by a rank clue
		val trash = hand.count: o =>
			val card = state.deck(o)
			!card.clued && card.id().exists(i => i.rank == rank && state.isBasicTrash(i))

		if fillIns < 2 && trash == 0 then
			return false

	if suit.brownish && prev.common.thinksLoaded(prev, receiver) then
		return false

	if "Dark Rainbow|Dark Prism".r.unanchored.matches(suit.name) then
		val completed = prev.common.hypoStacks(suitIndex) == state.maxRanks(suitIndex)
		val savedCrit = orders.exists: o =>
			val card = state.deck(o)

			o != focus &&
			!card.clued && card.id().exists: i =>
				state.isCritical(i) &&
				i.rank != 5 &&
				!DARK.matches(state.variant.suits(i.suitIndex).name)

		if !completed && !savedCrit then
			return false

	// If there is a dark colour, save with that, otherwise red.
	val muddySaveColour = if !state.includesVariant("Black|Dark Brown|Dark Pink".r) then 0 else
		state.variant.suits.length - 2

	// Note that critical 2,3,4 can be saved with anything.
	if suit.name.contains("Muddy") && clue.value != muddySaveColour && !(state.isCritical(id) && Set(2,3,4).contains(rank)) then
		return false

	if suit.name.contains("Cocoa") && clue.value != muddySaveColour then
		return false

	if suit.inverted && suit.dark && (rank == 1 || rank == 2 || rank == 5) then
		return false

	state.isCritical(id) ||
	(suit.brownish && rank == 2) ||
	(suit.inverted && (rank == 3 || rank == 4))

def rankSave(prev: HGroup, action: ClueAction, id: Identity, focus: Int): Boolean =
	val state = prev.state
	val ClueAction(giver, receiver, orders, clue) = action
	val hand = state.hands(receiver)
	val Identity(suitIndex, rank) = id
	val thought = prev.common.thoughts(focus)

	if !thought.possible.contains(id) || state.isBasicTrash(id) || state.deck(focus).id().exists(_.rank != rank) || state.isPlayable(id) then
		return false

	val flushClueSave = prev.conv2pOn && orders.contains(hand.head) && hand.forall(o => o == hand.head || prev.isSaved(o)) && !prev.isSaved(hand.head)

	// Don't consider save on k3,k4 (or dark i3,i4) with rank
	// TODO: Florrat Save
	if !flushClueSave && "Black|Dark Pink".r.unanchored.matches(state.variant.suits(suitIndex).name) && (rank == 3 || rank == 4) then
		return false

	val loaded34 = prev.common.thinksLoaded(prev, receiver) &&
		(state.variant.suits.exists(s => s.whitish && !s.brownish) || state.includesVariant("Dark Rainbow|Dark Prism".r)) &&
		(rank == 3 || rank == 4)

	if loaded34 then
		return false

	// Breaks pink promise
	if state.variant.pinkish && clue.kind == ClueKind.Rank && rank != clue.value then
		return false

	(state.isCritical(id) && rank != 1) || rank == 2

enum SymmetricInterp:
	case NoInterp
	case Stall(interp: StallInterp)

enum SpecialClueResult:
	case SpecialClue(newGame: HGroup)
	case NoInterp(interp: SymmetricInterp, thinksStall: FastBitSet)

def interpSpecialClue(ctx: ClueContext): SpecialClueResult =
	val ClueContext(prev, game, action, _) = ctx
	val (common, state) = (game.common, game.state)
	val ClueAction(giver, receiver, orders, clue) = action
	val FocusResult(focus, chop, positional) = ctx.focusResult

	lazy val USELESS = SpecialClue(game.withMove(ClueInterp.Useless))
	lazy val MISTAKE = SpecialClue(game.withMove(ClueInterp.Mistake))

	if game.conv2pOn then
		val tempoFillIn = state.hands(receiver).find: o =>
			prev.state.deck(o).clued &&
			game.common.orderKp(game, o) &&
			!prev.common.hypoPlays.contains(o)

		tempoFillIn match
			case Some(order) =>
				Log.info(s"2p tempo reveal on $order!")
				return SpecialClue(game.withMove(ClueInterp.Reveal))
			case None => ()

	checkHFix(ctx) match
		case Some(newGame) => return SpecialClue(newGame)
		case None => ()

	val stall = stallingSituation(ctx)
	val thinksStall = stall.map(_._2).getOrElse(FastBitSet.empty)
	val asymmetricStall =
		thinksStall.nonEmpty &&
		thinksStall.size < state.numPlayers &&
		!thinksStall.contains(giver)		// it's always a valid stall if the giver thinks it's a stall

	if stall.isDefined then
		val (interp, thinksStall) = stall.get

		if asymmetricStall then
			Log.warn(s"asymmetric! only ${thinksStall.map(state.names)} think stall")

		else if thinksStall.nonEmpty then
			Log.info(s"stalling situation $interp")

			return SpecialClue:
				game.when(_.inEarlyGame && interp == StallInterp.Stall5):
					_.copy(stalled5 = true)
				// Pink promise on stalls
				.when(_.state.variant.pinkish && clue.kind == ClueKind.Rank):
					_.withThought(focus)(t => t.copy(inferred = t.inferred.filter(_.rank == clue.value)))
				.copy(stallInterp = Some(interp))
				.withMove(if interp == StallInterp.SaveLHS then ClueInterp.Save else ClueInterp.Stall)

	def validDistribution(ids: IdentitySet) =
		game.me.thoughts(focus).id(infer = true) match
			case Some(id) => ids.contains(id)
			case None     => game.me.thoughts(focus).inferred.forall(ids.contains)

	distributionClue(prev, game, action, focus) match
		case Some(ids) if validDistribution(ids) =>
			Log.info(s"distribution clue for [${ids.fmt(state)}]! ${game.me.strInfs(state, focus)}")

			return SpecialClue:
				game.withThought(focus): t =>
					t.copy(
						inferred = t.possible.intersect(ids),
						infoLock = t.possible.intersect(ids).toOpt,
						reset = false
					)
				.withMeta(focus)(_.copy(focused = true))
				.withMove(ClueInterp.Distribution)
		case _ => ()

	if game.level >= Level.BasicCM then
		def saveCtx(g: HGroup) =
			g.copy(savedCtx = g.savedCtx.updated(giver, Some(ctx.copy(
				prev = prev.copy(savedCtx = Vector.fill(state.numPlayers)(None)),
				game = game.copy(savedCtx = Vector.fill(state.numPlayers)(None))
			))))

		interpretTcm(ctx) match
			case None => ()
			case Some(tcm) =>
				if game.inEndgamePace then
					return USELESS
				else
					return SpecialClue:
						handleTcm(ctx, tcm, notStall = thinksStall.isEmpty).pipe(saveCtx)

		interpret5cm(ctx) match
			case Result5cm.Mistake => return MISTAKE
			case Result5cm.Cm(cm5) if !thinksStall.contains(receiver) =>
				Log.info(s"5cm, saving ${state.logId(cm5)} $cm5")
				return SpecialClue:
					performCM(game, List(cm5)).withMove(evaluateCM(ctx, List(cm5))).pipe(saveCtx)
			case _ => ()

	val pinkTrashFix = state.variant.pinkish &&
		!positional.contains(Positional.Pink) && clue.kind == ClueKind.Rank &&
		orders.forall(o => prev.state.deck(o).clued && game.knownAs(o, PINKISH)) &&
		state.variant.suits.zipWithIndex.forall: (suit, suitIndex) =>
			!suit.pinkish ||
			common.isTrash(game, Identity(suitIndex, clue.value), focus)
		&&
		game.common.thoughts(focus).possible.difference(state.criticalSet).exists:
			common.isTrash(game, _, focus)

	if pinkTrashFix then
		Log.info(s"pink trash fix!")

		if prev.meta(focus).trash then
			Log.warn("nonsensical burn!")
			return USELESS

		return SpecialClue:
			game.withThought(focus): t =>
				val newInferred = t.possible.filter(common.isTrash(game, _, focus))
				t.copy(
					inferred = newInferred,
					infoLock = newInferred.toOpt
				)
			.withMeta(focus): m =>
				m.copy(trash = m.trash ||
					state.variant.suits.zipWithIndex.forall: (suit, suitIndex) =>
						!suit.pinkish ||
						game.state.isBasicTrash(Identity(suitIndex, clue.value))
				)
			.withMove:
				if giver == state.ourPlayerIndex && !state.deck(focus).id().exists(game.me.isTrash(game, _, focus)) then
					ClueInterp.Mistake
				else
					ClueInterp.Fix

	val specialOrangeSituation = state.variant.inverted &&
		clue.kind == ClueKind.Colour &&
		state.variant.colourableSuits(clue.value).inverted

	if specialOrangeSituation then
		val chopFix = chop && state.deck(focus).id().exists: id =>
			state.isBasicTrash(id) ||
			(id.rank == 3 || id.rank == 4) ||
			visibleFind(state, common, id, infer = true, excludeOrder = focus).exists: o =>
				game.me.thoughts(o).matches(id) ||
				(game.me.thoughts(o).matches(id, assume = true) && game.me.thoughts(o).possible.contains(id))

		if chopFix then
			val poss = game.common.thoughts(focus).possible.filter: id =>
				!state.isPlayable(id) &&
				state.isInverted(id) &&
				(state.isBasicTrash(id) ||
					(id.rank != 2 && id.rank != 5) ||
					visibleFind(state, common, id, infer = true, excludeOrder = focus).exists: o =>
						game.me.thoughts(o).matches(id) ||
						(game.me.thoughts(o).matches(id, assume = true) && game.me.thoughts(o).possible.contains(id))
				)

			if poss.forall(state.isBasicTrash) then
				Log.info(s"orange fix on $focus! (trash, ${poss.fmt(state)})")

				if giver == state.ourPlayerIndex && state.deck(focus).id().exists(state.isUseful) then
					Log.error("mistake!")
					return MISTAKE

				return SpecialClue:
					game.withThought(focus)(_.copy(inferred = poss, reset = true))
						.withMeta(focus)(_.copy(trash = true))
						.withMove(ClueInterp.Reveal)
			else
				Log.info(s"orange fix on $focus! ${poss.fmt(state)}")

				if giver == state.ourPlayerIndex && state.deck(focus).id().exists(!poss.contains(_)) then
					Log.error("mistake!")
					return MISTAKE

				return SpecialClue:
					game.withThought(focus)(_.copy(inferred = poss))
						.withMove(ClueInterp.Reveal)

		val playFix = orders.find: o =>
			prev.common.orderPlayable(prev, o) &&
			!prev.common.thinksInverted(prev.state, o) &&
			state.isInverted(o)

		if playFix.isDefined then
			Log.info(s"orange play fix! ${playFix.get}")
			return SpecialClue(game.withMove(ClueInterp.Fix))

	if prev.state.deck(focus).clued && positional.isEmpty then
		if game.level >= Level.Fix then
			val fixTarget = Option.when(clue == BaseClue(ClueKind.Rank, 1)):
				prev.next1(orders.filter(prev.unknown1))
			.flatten.getOrElse(focus)

			if prev.common.hypoPlays.contains(fixTarget) && common.thoughts(fixTarget).possible.intersect(state.trashSet).nonEmpty then
				Log.info(s"no info fix clue on $fixTarget! not inferring anything else")

				val badFix = giver == state.ourPlayerIndex && !game.me.orderTrash(game, fixTarget)

				return SpecialClue:
					game.withThought(fixTarget)(t => t.copy(inferred = t.possible.intersect(state.trashSet)))
						.withMeta(fixTarget)(_.copy(trash = true))
						.withMove(if badFix then ClueInterp.Mistake else ClueInterp.Fix)

		val uselessReclue =
			prev.common.hypoPlays.contains(focus) ||
			game.me.thoughts(focus).id().exists: id =>
				prev.common.hypoStacks(id.suitIndex) >= id.rank

		if uselessReclue then
			Log.warn("nonsensical burn!")
			return USELESS

	if prev.meta(focus).status == CardStatus.GentlemansDiscard then
		Log.warn("nonsensical burn on gd!")
		return USELESS

	if game.level < Level.TrashMoves && chop && game.common.orderKt(game, focus) then
		Log.warn("out-of-level trash push! interpreting burn")
		return USELESS

	if asymmetricStall then
		NoInterp(SymmetricInterp.Stall(stall.get._1), thinksStall)
	else
		NoInterp(SymmetricInterp.NoInterp, thinksStall)
