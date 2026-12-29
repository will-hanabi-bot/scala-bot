package scala_bot.hgroup

import scala_bot.basics._
import scala_bot.lib.FastBitSet
import scala_bot.utils._
import scala_bot.logger.Log

case class ClueContext(prev: HGroup, game: HGroup, action: ClueAction, focusOverride: Option[FocusResult] = None):
	inline def common = game.common
	inline def state = game.state

	lazy val focusResult = focusOverride.getOrElse(game.determineFocus(prev, action))

	def withFocus(newFocus: Int): ClueContext =
		copy(focusOverride = Some(focusResult.copy(focus = newFocus)))

/** Returns the appropriate clue interpretation given the newly chop moved cards. */
def evaluateCM(ctx: ClueContext, chopMoved: Seq[Int]): ClueInterp =
	val ClueContext(prev, game, action, _) = ctx
	val state = game.state
	val ClueAction(giver, receiver, _, clue) = action

	val betterTcmAvailable = chopMoved.find: o =>
		o > chopMoved.min &&
		state.allValidClues(receiver).exists: clue =>
			val touched = state.clueTouched(state.hands(receiver), clue)
			touched.length == 1 && touched.head == o

	// Chop is a playable inverted card
	if state.deck(chopMoved.min).id().exists(id => state.isInverted(id) && state.isPlayable(id)) then
		ClueInterp.Mistake
	else if chopMoved.forall(state.deck(_).id().exists(id => state.isBasicTrash(id) || id.rank == 1)) then
		if chopMoved.forall(game.common.orderKt(game, _)) then
			ClueInterp.Useless
		else
			ClueInterp.Mistake
	else if chopMoved.forall(o => state.deck(o).id().exists(game.me.isTrash(game, _, o))) then
		ClueInterp.Useless
	else if betterTcmAvailable.isDefined then
		// Log.info(s"better tcm available focusing ${betterTcmAvailable.get}!")
		ClueInterp.Mistake
	else
		ClueInterp.Discard

def unacceptableClue(prev: HGroup, game: HGroup, action: ClueAction): Boolean =
	val state = game.state
	val ClueAction(giver, receiver, orders, clue) = action

	val fSymmetric = state.heldOrders.find: o =>
		game.isBlindPlaying(o) &&
		!prev.isBlindPlaying(o) &&
		prev.waiting.exists: wc =>
			wc.symmetric && wc.connections.existsM:
				case f: FinesseConn => f.order == o

	if fSymmetric.isDefined then
		Log.warn(s"clue finesses ${fSymmetric.get}, preventing a symmetric finesse from being dispoven!")
		return true

	val focus = game.determineFocus(prev, action).focus
	val stompedTrashFinesse = state.heldOrders.find: o =>
		prev.provingTrash(o, giver) && (
			(orders.contains(o) && (focus == o || game.common.orderKp(game, o, excludeTrash = true))) ||
			game.waiting.exists(w => w.turn == state.turnCount && w.connections.exists(_.order == o))
		)

	if stompedTrashFinesse.isDefined then
		Log.warn(s"clue causes ${stompedTrashFinesse.get} to play, confusing an unconfirmed trash finesse!")
		return true

	if game.lastMove == Some(ClueInterp.Play) && playablesResult(prev, game)._2.isEmpty then
		// Log.info(s"${prev.me.hypoPlays.fmt} ${game.me.hypoPlays.fmt}")
		Log.warn("play clue with no new playables! (duped existing playable?)")
		return true

	val newPlayables = state.heldOrders.filter: o =>
		game.gainedStatus(game, o, CardStatus.Finessed) ||
		game.gainedStatus(game, o, CardStatus.CalledToPlay)

	val badPlay = newPlayables.find: o =>
		!(game.me.hypoPlays.contains(o) || (prev.inEndgamePace && state.deck(o).id().exists(state.isPlayable)))

	if badPlay.isDefined then
		Log.warn(s"clue ${action.fmt(state)} results in ${state.logId(badPlay.get)} ${badPlay.get} looking playable! ${game.me.hypoPlays.fmt}")
		return true

	val badTrash = state.heldOrders.find: o =>
		!prev.meta(o).trash && game.meta(o).trash &&
		state.deck(o).id().exists: id =>
			state.isUseful(id) && visibleFind(prev.state, prev.players(giver), id, excludeOrder = o).isEmpty

	if badTrash.isDefined then
		Log.warn(s"clue ${action.fmt(state)} results in ${state.logId(badTrash.get)} ${badTrash.get} looking trash!")
		return true

	val chopMoved = state.hands(receiver).filter(o => !prev.isCM(o) && game.isCM(o))
	if game.lastMove == Some(ClueInterp.Play) && chopMoved.nonEmpty && chopMoved.forall(state.deck(_).id().exists(state.isBasicTrash)) then
		Log.warn("did not chop move any valuable cards!")
		return true

	def distance5(g: HGroup, playerIndex: Int) =
		g.chop(playerIndex).flatMap: chop =>
			val oldest5 = state.hands(playerIndex).findLast: o =>
				val card = state.deck(o)

				!card.clued &&
				o > chop &&
				card.id().exists: id =>
					id.rank == 5 && !state.variant.suits(id.suitIndex).brownish

			oldest5.filter: o =>
				val ordersCloserToChop = state.hands(playerIndex).filter(o2 => o2 < o && o2 >= chop)

				// Doesn't count as a 5 Stall if there is a card closer to chop that would be touched by 5
				!ordersCloserToChop.exists: o2 =>
					state.deck(o2).id().exists(state.variant.idTouched(_, BaseClue(ClueKind.Rank, 5)))
			.map(g.chopDistance(playerIndex, _))

	if giver == state.ourPlayerIndex && game.lastMove == Some(ClueInterp.Stall) && game.stallInterp == Some(StallInterp.Stall5) then
		val dist5 = prev.chopDistance(receiver, orders.filter(o => !prev.state.deck(o).clued && prev.meta(o).status != CardStatus.ChopMoved).min)

		val bad5Stall = (0 until state.numPlayers).exists: i =>
			i != giver &&
			distance5(prev, i).exists(_ < dist5)

		if bad5Stall then
			Log.warn(s"gave 5 stall to 5 not closest to chop!")
			return true

	false

def checkHFix(ctx: ClueContext): Option[HGroup] =
	val ClueContext(prev, game, action, _) = ctx
	val state = game.state
	val FocusResult(focus, chop, _) = ctx.focusResult
	val ClueAction(giver, _, orders, clue) = action

	checkFix(prev, game, action) match
		// Check for pink 1's fix, which won't be caught by checkFix().
		case FixResult.None if state.variant.pinkish && state.playStacks.contains(0) =>
			val fixed = orders.filter: o =>
				!prev.meta(o).focused &&
				// state.deck(o).rank != 1 &&
				prev.common.thoughts(o).inferred.forall(_.rank == 1) &&
				!prev.common.thoughts(o).possible.forall(_.rank == 1) &&
				!prev.waiting.exists(wc => wc.connections.exists(_.order == o) && !prev.xmeta(o).idUncertain) && {
					(clue.kind == ClueKind.Rank && clue.value != 1) ||
					(clue.kind == ClueKind.Colour && game.knownAs(o, PINKISH) && !prev.knownAs(o, PINKISH))
				}

			Option.when(fixed.nonEmpty):
				val promise = clue.kind == ClueKind.Rank && !(chop && (clue.value == 2 || clue.value == 5))
				val fixedOrder = prev.next1(fixed).get

				val mistake = state.deck(fixedOrder).id().exists: id =>
					if promise then id.rank != clue.value else id.rank == 1

				if mistake then
					Log.error("looked like pink fix but didn't match possible interpretations?")
				else
					Log.info(s"pink fix${if promise then " promise" else ""}! $fixedOrder")

				game.withThought(fixedOrder): t =>
					val newInferred =
						if promise then
							t.possible.filter(i => i.rank == clue.value && !state.isPlayable(i))
						else
							t.possible.difference(state.playableSet)
					t.copy(
						inferred = newInferred,
						infoLock = newInferred.toOpt
					)
				.pipe: g =>
					orders.foldLeft(g): (acc, o) =>
						if o == fixedOrder then acc else
							acc.withThought(o)(t => t.copy(inferred = t.possible))
				.withMove(if !mistake then ClueInterp.Fix else ClueInterp.Mistake)

		case FixResult.Normal(cluedResets, duplicateReveals) =>
			Log.info(s"fix clue! not inferring anything else $cluedResets $duplicateReveals")
			Some(game.withMove(ClueInterp.Fix))

		case _ => None

def interpClue(ctx: ClueContext): HGroup =
	val ClueContext(prev, game, action, _) = ctx
	val ClueAction(giver, _, orders, clue) = action

	if game.state.variant.emptyClues && orders.isEmpty then
		Log.highlight(Console.YELLOW, "empty clue!")
		return game.withMove(ClueInterp.Useless)

	interpSpecialClue(ctx) match
		case SpecialClueResult.SpecialClue(newGame) => return newGame
		case SpecialClueResult.NoInterp(interp, thinksStall) =>
			interpNormalClue(ctx, interp, thinksStall)

def interpNormalClue(ctx: ClueContext, symmetricInterp: SymmetricInterp, thinksStall: FastBitSet) =
	val ClueContext(prev, game, action, _) = ctx
	val (common, state) = (game.common, game.state)
	val ClueAction(giver, receiver, orders, clue) = action

	val FocusResult(focus, chop, positional) = ctx.focusResult

	val saveInfo = if !chop then Nil else
		for
			inf <- common.thoughts(focus).inferred
			commonRes = checkSave(ctx, inf, prev.common) if commonRes.isValid
			realRes = checkSave(ctx, inf, prev.players(giver))
		yield
			val sym = !realRes.isValid || !state.deck(focus).matches(inf, assume = true)
			val fp = SaveFP(inf, symmetric = sym)
			val link = commonRes match
				case SaveResult.Conditional(l) => Some(l)
				case _ => None
			(fp, link)

	val savePoss = saveInfo.map(_._1)
	val saveLinks = saveInfo.flatMap(_._2)

	if savePoss.nonEmpty then
		Log.info(s"found saves: [${savePoss.foldLeft(IdentitySet.empty)((a, fp) => a.union(fp.ids)).fmt(state)}]")

	val initialLooksDirect = common.thoughts(focus).id().isEmpty &&
		(action.clue.kind == ClueKind.Colour || savePoss.nonEmpty || positional.isDefined)

	def knownDupe(focusOrder: Int, inf: Identity) =
		state.heldOrders.exists: o =>
			o != focusOrder &&
			prev.state.deck(o).clued &&
			game.players(giver).thoughts(o).matches(inf, infer = true) && {			// giver knows about it, and
				game.players(receiver).thoughts(o).matches(inf, infer = true) ||		// either target knows about it too, or
				(state.ourHand.contains(o) && game.me.thoughts(o).matches(inf, infer = true))	// we know we have it in our hand
			}

	val normalFocusPoss =
		common.thoughts(focus).inferred.filter: inf =>
			!prev.invalidFocus(giver, clue, inf, ctx.focusResult) &&
			!knownDupe(focus, inf) &&
			!savePoss.exists(fp => fp.ids.contains(inf) && !fp.symmetric)
		.flatMap:
			connect(ctx, _, initialLooksDirect, thinksStall)

	val hasNormalBluff = normalFocusPoss.exists(nfp => nfp.isBluff && !explainedByOwnHand(game, action, focus, nfp.ids))
	val rawTrashFocusPoss = connectTrashFinesses(ctx, initialLooksDirect, thinksStall, savePoss = savePoss).filterNot: fp =>
		hasNormalBluff && fp.connections.headOption.exists(c => c.isInstanceOf[FinesseConn] && c.reacting == state.nextPlayerIndex(giver))

	val considerTrash = rawTrashFocusPoss.nonEmpty && (
		receiver == state.ourPlayerIndex ||
		rawTrashFocusPoss.exists(fp => !fp.symmetric && !fp.isBlindTrashFinesse) ||
		!normalFocusPoss.exists(fp => !fp.symmetric && state.deck(focus).id().exists(fp.ids.contains))
	)

	val focusPoss =
		if considerTrash then
			normalFocusPoss.filterNot(fp => rawTrashFocusPoss.exists(_.ids.intersect(fp.ids).nonEmpty)) ++ rawTrashFocusPoss
		else
			normalFocusPoss

	val simplest =
		val possible = (savePoss ++ focusPoss)
			.filter: fp =>
				game.players(receiver).thoughts(focus).possible.intersect(fp.ids).nonEmpty ||
				game.players(giver).thoughts(focus).possible.intersect(fp.ids).nonEmpty

		occamsRazor(ctx, possible, receiver)

	val noSelf = !game.allowFindOwn ||
		giver == state.ourPlayerIndex ||
		simplest.exists(fp => !fp.symmetric && state.deck(focus).id().exists(fp.ids.contains)) ||
		(positional.contains(Positional.TrashPush) && receiver == state.ourPlayerIndex)

	{
		if noSelf then
			if simplest.isEmpty then
				Log.warn("no inferences!")

				if game.inEndgamePace && clue.kind == ClueKind.Colour && orders.length == 1 && game.common.thoughts(focus).id().nonEmpty && state.numPlayers == 2 then
					game.withMove(ClueInterp.Useless)
				else
					game.withMove(ClueInterp.Mistake)
			else
				Log.info(s"simplest focus possibilities [${simplest.foldLeft(IdentitySet.empty)((a, fp) => a.union(fp.ids)).fmt(state)}]")
				resolveClue(ctx, simplest, symmetricInterp, initialLooksDirect, thinksStall)
		else
			Log.highlight(Console.YELLOW, s"finding own!")

			val looksDirect = game.players(receiver).thoughts(focus).id().isEmpty &&
				simplest.nonEmpty && {
					clue.kind == ClueKind.Colour ||
					positional.isDefined ||
					savePoss.nonEmpty ||
					// Looks like an existing possibility
					focusPoss.exists: fp =>
						game.players(receiver).thoughts(focus).possible.intersect(fp.ids).nonEmpty &&
						fp.connections.forall: c =>
							(c.isInstanceOf[KnownConn] || (c.isInstanceOf[PlayableConn] && c.reacting != state.ourPlayerIndex)) &&
							!game.isBlindPlaying(c.order)		// A blind-playing card is still unknown
				}

			val normalOwnFps =
				common.thoughts(focus).inferred.filter: inf =>
					!game.invalidFocus(giver, clue, inf, ctx.focusResult) &&
					!knownDupe(focus, inf) &&
					!(savePoss.exists(fp => fp.ids.contains(inf) && !fp.symmetric) || simplest.exists(fp => fp.ids.contains(inf) && !fp.symmetric))
				.flatMap:
					connect(ctx, _, looksDirect, thinksStall, findOwn = Some(state.ourPlayerIndex))

			val trashOwnFps = connectTrashFinesses(ctx, looksDirect, thinksStall, savePoss = savePoss, findOwn = Some(state.ourPlayerIndex))
			val ownFps = normalOwnFps ++ trashOwnFps

			val filtered = filterFps(ctx, simplest ++ ownFps)
			val simplestOwn = occamsRazor(ctx, filtered, state.ourPlayerIndex, actualId = game.me.thoughts(focus).id())

			if simplestOwn.isEmpty then
				Log.warn("no inferences!")

				if giver != state.ourPlayerIndex && game.state.variant.inverted && chop && clue.kind == ClueKind.Colour && state.variant.colourableSuits(clue.value).inverted then
					Log.info(s"orange fix on trash!")
					game.withThought(focus)(t => t.copy(inferred = IdentitySet.empty))
						.withMeta(focus)(_.copy(trash = true))
						.withMove(ClueInterp.Fix)
				else if game.level >= Level.Context && chop && orders.size > 1 then
					val newFocus = orders.max
					val newCtx = ctx.withFocus(newFocus)

					Log.highlight(Console.YELLOW, s"attempting focus inversion to $newFocus!")

					val looksDirect = common.thoughts(newFocus).id().isEmpty &&
						(action.clue.kind == ClueKind.Colour || savePoss.nonEmpty || positional.isDefined)

					val focusPoss = common.thoughts(newFocus).inferred.filter: inf =>
						!prev.invalidFocus(giver, clue, inf, newCtx.focusResult) &&
						!knownDupe(newFocus, inf) &&
						!savePoss.exists(fp => fp.ids.contains(inf) && !fp.symmetric)
					.flatMap:
						connect(newCtx, _, looksDirect, thinksStall)

					val newSimplest =
						val possible = focusPoss.filter: fp =>
							game.players(receiver).thoughts(newFocus).possible.intersect(fp.ids).nonEmpty ||
							game.players(giver).thoughts(newFocus).possible.intersect(fp.ids).nonEmpty

						Log.info(s"focus poss ${focusPoss.map(_.ids.fmt(state))} ${possible.map(_.ids.fmt(state))} ${newCtx.focusResult.focus}")

						occamsRazor(newCtx, possible, receiver)

					if newSimplest.isEmpty then
						Log.warn(s"no inferences! (still)")
						game.withMove(ClueInterp.Mistake)
					else
						Log.info(s"simplest focus possibilities [${newSimplest.foldLeft(IdentitySet.empty)((a, fp) => a.union(fp.ids)).fmt(state)}]")
						resolveClue(newCtx, newSimplest, symmetricInterp, looksDirect, thinksStall)
				else
					game.withMove(ClueInterp.Mistake)
			else
				resolveClue(ctx, simplestOwn, symmetricInterp, looksDirect, thinksStall, ambiguousOwn = if savePoss.nonEmpty then Nil else ownFps.filter(fp => filtered.contains(fp) && !simplestOwn.contains(fp) && !fp.symmetric))
	}
	.when(g => g.lastMove != Some(ClueInterp.Mistake) && saveLinks.nonEmpty): g =>
		val activeLinks = saveLinks.filter(l => g.common.thoughts(focus).inferred.contains(l.id))
		val condWcs =
			if receiver != state.ourPlayerIndex then Nil else
				activeLinks.map(_.id).distinct.filter: inf =>
					!prev.invalidFocus(giver, clue, inf, ctx.focusResult) &&
					!knownDupe(focus, inf)
				.flatMap(connect(ctx, _, initialLooksDirect, thinksStall))
				.collect:
					case fp if fp.connections.exists(c => !c.isInstanceOf[KnownConn] || g.isBlindPlaying(c.order)) && fp.connections.forall(_.reacting != receiver) =>
						fp.toWC(giver, receiver, state.turnCount, focus, ambiguousSelf = true)

		g.copy(
			common = if activeLinks.isEmpty then g.common else g.common.copy(saveLinks = activeLinks.toList ++ g.common.saveLinks),
			waiting = g.waiting ++ condWcs
		)
	.when(g => g.lastMove != Some(ClueInterp.Mistake) && g.level >= Level.TempoClues && state.numPlayers > 2): g =>
		val newCtx = ctx.copy(game = g)
		interpretTccm(newCtx) match
			case Some(tccm) if thinksStall.isEmpty =>
				performCM(g, tccm).withMove(evaluateCM(newCtx, tccm), overwrite = true)
			case Some(_) =>
				Log.info("stalling situation, tempo clue stall!")
				g.withMove(ClueInterp.Stall, overwrite = true).copy(stallInterp = Some(StallInterp.Tempo))
			case _ =>
				g

	.when(_.state.variant.pinkish && clue.isEq(ClueKind.Rank, 1)): g =>
		// Pink 1's Assumption
		orders.filter(g.unknown1).foldLeft(g): (acc, o) =>
			acc.withThought(o)(t => t.copy(inferred = t.inferred.filter(_.rank == 1)))
