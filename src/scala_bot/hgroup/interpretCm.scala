package scala_bot.hgroup

import scala_bot.basics._
import scala_bot.utils._
import scala_bot.logger.Log

def trashClueUsefulIds(prev: HGroup, game: HGroup, action: ClueAction, focus: Int): IdentitySet =
	val (common, state) = (game.common, game.state)
	val ClueAction(_, _, orders, clue) = action
	val thought = common.thoughts(focus)

	val promisedIds = thought.possible.filter: id =>
		state.variant.idTouched(id, clue) &&
		(clue.kind != ClueKind.Rank || state.variant.rankMods.exists(_.contains(VarMod.Deceptive)) || id.rank == clue.value)

	promisedIds.filter: id =>
		!(
			state.isBasicTrash(id) ||
			visibleFind(state, common, id, excludeOrder = focus).nonEmpty ||
			// If we allow inferring, the card must have been clued before this clue
			visibleFind(state, common, id, infer = true, excludeOrder = focus, cond = (_, o) => prev.isTouched(o) && game.me.thoughts(o).matches(id, assume = true)).nonEmpty ||
			// Only touching 1 new card and stale
			(game.level >= Level.Context && orders.count(!prev.state.deck(_).clued) == 1 && game.meta(focus).staleIds.contains(id))
		)

def isTrashClue(prev: HGroup, game: HGroup, action: ClueAction, focus: Int): Boolean =
	val state = game.state
	val ClueAction(giver, receiver, _, _) = action
	val usefulIds = trashClueUsefulIds(prev, game, action, focus)

	if usefulIds.isEmpty then
		!prev.common.orderKp(game, focus)
	else
		// game.level >= Level.TrashMoves &&
		usefulIds.length == 1 &&
		state.isCritical(usefulIds.head) && {
			val id = usefulIds.head
			playersUntil(state.numPlayers, state.nextPlayerIndex(receiver), giver).exists: p =>
				state.hands(p).exists: o =>
					if p == state.ourPlayerIndex then
						game.me.thoughts(o).possible.contains(id)
					else
						state.deck(o).matches(id)
		}

/**
  * Checks whether a Trash Chop Move was performed.
  * Returns the orders of any chop moved cards.
 */
def interpretTcm(ctx: ClueContext, log: Boolean = true, assume: Boolean = false): Option[Seq[Int]] =
	val ClueContext(prev, game, action, _) = ctx
	val state = game.state

	val ClueAction(_, receiver, orders, _) = action
	val focus = ctx.focusResult.focus

	if ctx.focusResult.positional.contains(Positional.TrashPush) then
		return None

	val tcm =
		!prev.state.deck(focus).clued &&
		(assume || isTrashClue(prev, game, action, focus))

	if !tcm then
		return None

	val oldestTrash = orders.filter(!prev.state.deck(_).clued).min

	val cmOrders = state.hands(receiver).filter: o =>
		o < oldestTrash && !state.deck(o).clued && !game.meta(o).cm

	if cmOrders.isEmpty then
		if log then Log.highlight(Console.CYAN, s"no cards to tcm")
		None
	else
		if log then Log.highlight(Console.CYAN, s"trash chop move on ${cmOrders.map(state.logId)}")
		Some(cmOrders)

def handleTcm(ctx: ClueContext, tcm: Seq[Int], notStall: Boolean) =
	val ClueContext(prev, game, action, _) = ctx
	val (common, state) = (game.common, game.state)
	val ClueAction(giver, receiver, orders, clue) = action

	// Prefer TCCM over TCM
	val newObvious = common.obviousPlayables(game, receiver)
	val oldObvious = prev.common.obviousPlayables(game, receiver)

	if newObvious.exists(!oldObvious.contains(_)) then
		if game.level < Level.TempoClues then
			Log.info("preferring tempo clue that provides trash!")
			game.withMove(ClueInterp.Reveal)
		else
			interpretTccm(ctx) match
				case Some(tccm) if notStall =>
					Log.info("preferring TCCM over TCM!")
					performCM(game, tccm).withMove(evaluateCM(ctx, tccm))
				case Some(_) =>
					Log.info("stalling situation, tempo clue stall!")
					game.withMove(ClueInterp.Stall).copy(stallInterp = Some(StallInterp.Tempo))
				case _ =>
					Log.info(s"valuable tempo clue!")
					game.withMove(ClueInterp.Reveal)
	else
		// All newly cards are trash, except to the right of a gd note
		orders.takeWhile(game.meta(_).status != CardStatus.GentlemansDiscard).foldLeft(game): (acc, order) =>
			if prev.state.deck(order).clued || common.thoughts(order).id().isDefined then acc else
				acc.withThought(order): t =>
					val newInferred = t.possible.intersect(state.trashSet)
					t.copy(
						inferred = newInferred,
						infoLock = newInferred.toOpt
					)
				.withMeta(order)(_.copy(trash = true))
		.pipe(performCM(_, tcm))
		.pipe: g =>
			lazy val badTCM = game.chop(receiver).exists: oldChop =>
				state.deck(oldChop).id().exists: chopId =>
					state.isBasicTrash(chopId) ||
					tcm.exists(o => o != oldChop && state.deck(o).matches(chopId)) ||
					state.hands(receiver).exists(o => o != oldChop && game.me.thoughts(o).matches(chopId, infer = true) && game.isSaved(o)) ||
					// Could be directly clued
					state.allValidClues(receiver).exists: clue =>
						val directList = state.clueTouched(state.hands(receiver), clue)

						// Clue must touch all non-trash CM'd cards
						tcm.forall: o =>
							state.deck(o).id().exists(state.isBasicTrash) ||
							directList.contains(o)
						&&
						// Must have no bad touch
						!directList.exists: o =>
							!prev.state.deck(o).clued &&
							state.deck(o).id().exists(state.isBasicTrash)
						&&
						// Clue must be valid
						(game.noRecurse ||
							prev.copy(noRecurse = true, allowFindOwn = false).simulateClue(Action.fromClue(prev.state, clue, giver)).lastMove != Some(ClueInterp.Mistake))

			val lastMove = evaluateCM(ctx, tcm) match
				case ClueInterp.Discard if badTCM => ClueInterp.Mistake
				case x => x

			g.withMove(lastMove)

enum Result5cm:
	case None, Mistake
	case Cm(order: Int)

/**
  * Checks whether a 5's Chop Move was performed.
  * Returns the orders of any chop moved cards.
 */
def interpret5cm(ctx: ClueContext, log: Boolean = true): Result5cm =
	val ClueContext(prev, game, action, _) = ctx
	val state = game.state
	val ClueAction(_, receiver, orders, clue) = action
	val focus = ctx.focusResult.focus
	val chop = prev.chop(receiver)

	val not5cm =
		game.inEndgame ||
		clue != BaseClue(ClueKind.Rank, 5) ||
		prev.state.deck(focus).clued ||
		(game.inEarlyGame && game.level < Level.Stalling) ||
		chop.forall(orders.contains)

	if not5cm then
		return Result5cm.None

	orders.filter(o => o > chop.get && !prev.state.deck(o).clued).minOption match
		case None => Result5cm.None
		case Some(oldest5) =>
			val distance = prev.chopDistance(receiver, oldest5)

			if distance != 1 then
				if log then Log.info(s"rightmost 5 was clued $distance-away from chop, not 5cm!")
				Result5cm.None

			else if state.deck(oldest5).id().exists(_.rank != 5) then
				if log then Log.info(s"not a 5, not 5cm!")
				Result5cm.Mistake

			else if game.common.orderKt(game, chop.get) then
				if log then Log.info(s"saved card $chop has only trash possibilities!")
				Result5cm.None

			else
				Result5cm.Cm(chop.get)

def checkOcm(prev: HGroup, action: PlayAction | DiscardAction): Option[List[Int]] =
	val state = prev.state
	val (playerIndex, order, id) = action match
		case PlayAction(p, o, id) => (p, o, id)
		case DiscardAction(p, o, id, _) => (p, o, id)

	if prev.level < Level.BasicCM || id.forall(_.rank != 1) || prev.state.variant.pinkish || prev.state.playStacks.count(_ == 0) <= 1 then
		return None

	val unknown1s = state.hands(playerIndex).filter(prev.unknown1)
	val ordered1s = prev.order1s(unknown1s)

	val ambiguous1s = unknown1s.nonEmpty && {
		val possibleGDtargets = unknown1s.dropWhile(prev.meta(_).status != CardStatus.GentlemansDiscard)
		possibleGDtargets.length > 1 &&
		unknown1s.length > state.playStacks.count(_ == 0) &&
		possibleGDtargets.length < unknown1s.length
	}

	if ambiguous1s then
		Log.highlight(Console.CYAN, s"needed to disambiguate 1s! not ocm")
		return None

	val offset = ordered1s.indexOf(order)
	val target =
		val playerOffset = offset % (state.numPlayers - 1)
		if playerOffset == 0 then
			state.lastPlayerIndex(playerIndex)
		else
			(playerIndex + playerOffset) % state.numPlayers
	val cms = Math.ceil(offset.toDouble / (state.numPlayers - 1)).toInt

	if offset == -1 then
		None

	else if offset == 0 then
		Log.info("played unknown 1 in correct order, no ocm")
		None

	else
		prev.chop(target) match
			case None =>
				Log.warn(s"attempted to interpret ocm on ${state.names(target)}, but they had no chop!")
				None
			case Some(chop) =>
				val initial = (prev.withMeta(chop)(_.copy(status = CardStatus.ChopMoved)), List(chop))
				val (_, cmOrders) = (0 until cms - 1).foldLeft(initial):
					case ((g, orders), _) =>
						g.chop(target) match
							case None => (g, orders)
							case Some(order) =>
								(g.withMeta(order)(_.copy(status = CardStatus.ChopMoved)), order +: orders)

				if cmOrders.length < cms then
					Log.warn(s"attempted to interpret $cms ocms on ${state.names(target)} but only found $cmOrders!")
					None
				else
					Log.highlight(Console.CYAN, s"ocm on ${state.names(target)}, distance $offset orders $cmOrders")
					Some(cmOrders)

def interpretBombOcm(ctx: DiscardContext): Option[HGroup] =
	val DiscardContext(prev, game, action) = ctx

	if !action.failed then None else
		checkOcm(prev, action).map: orders =>
			val chop = orders.min
			val mistake = game.state.deck(chop).id().exists(game.state.isBasicTrash)

			if mistake then
				Log.warn("ocm on trash!")

			performCM(game, orders).copy(dcStatus = DcStatus.None)
				.checkDDA(action.playerIndex, action.identity)
				.withMove(if mistake then PlayInterp.Mistake else PlayInterp.OrderCM)

def interpretTccm(ctx: ClueContext): Option[List[Int]] =
	val ClueContext(prev, game, action, _) = ctx
	val (common, state) = (game.common.updateHypoStacks(game), game.state)
	val ClueAction(_, receiver, orders, clue) = action
	val FocusResult(focus, _, positional) = ctx.focusResult

	if game.inEndgame then
		Log.info("in endgame, not tccm")
		return None

	else if positional.isDefined then
		Log.info("positional, not tccm")
		return None

	if prev.common.thinksLocked(prev, receiver) then
		Log.info("receiver was locked, not tccm")
		return None

	if orders.forall(!prev.state.deck(_).clued) || orders.exists(o => !prev.state.deck(o).clued && !common.orderTrash(game, o)) then
		Log.info("touched at least 1 new card, not tccm")
		return None

	Log.info(s"checking tccm: old score ${prev.common.hypoStacks} ${prev.common.hypoPlays.fmt}, new score ${common.hypoStacks} ${common.hypoPlays.fmt}")

	if prev.common.hypoStacks.zip(common.hypoStacks).exists(s => s._1 > s._2) || prev.common.hypoScore + 1 != common.hypoScore then
		Log.info(s"new score is not 1 exactly more than old score, not tccm")
		return None

	state.deck(focus).id() match
		case Some(id) if !common.unknownPlays.contains(focus) && common.hypoStacks(id.suitIndex) < id.rank =>
			Log.info(s"${state.logId(id)} didn't become playable, not tccm")
			return None
		case _ => ()

	if state.heldOrders.exists(o => game.isBlindPlaying(o) && (!prev.isBlindPlaying(o) || game.newlyDefinite(prev, o))) then
		Log.info(s"caused finesse, not tccm")
		return None

	val focusThoughts = common.thoughts(focus)
	val notPromptable = focusThoughts.inferred.forall: id =>
		val prompt = prev.common.findPrompt(prev, receiver, id)
		prompt.exists(_ != focus)
	val id = focusThoughts.id(infer = true)

	if notPromptable && id.forall(_.rank != 5) then
		Log.info(s"tempo on non-promptable non-5, not tccm")
		return None

	game.chop(receiver) match
		case Some(chop) =>
			Log.info(s"tccm, chop moving ${if receiver == state.ourPlayerIndex then s"slot ${state.ourHand.indexOf(chop) + 1}" else state.logId(state.deck(chop))}")
			Some(List(chop))
		case None =>
			Log.warn("looked like tccm but no chop!")
			None

def performCM(game: HGroup, cmOrders: Seq[Int]) =
	val (newCommon, newMeta) = cmOrders.foldLeft((game.common, game.meta)) { (acc, order) =>
		val (common, meta) = acc

		(common.withThought(order): t =>
			t.copy(inferred = t.inferred.filter(!common.isTrash(game, _, order)))
		,
			meta.updated(order, meta(order).copy(status = CardStatus.ChopMoved))
		)
	}
	game.copy(
		common = newCommon,
		meta = newMeta
	)
