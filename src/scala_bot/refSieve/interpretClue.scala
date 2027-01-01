package scala_bot.refSieve

import scala_bot.basics._
import scala_bot.lib.FastBitSet
import scala_bot.utils._
import scala_bot.logger.Log

case class ClueContext(prev: RefSieve, game: RefSieve, action: ClueAction)

def determineFocus(ctx: ClueContext, push: Boolean, right: Boolean = false) =
	val ClueContext(prev, game, action) = ctx
	val state = game.state
	val newlyTouched = action.orders.filter(o => state.deck(o).clued && !prev.state.deck(o).clued)

	if newlyTouched.isEmpty then
		action.orders.max

	else if push then
		val hand = state.hands(action.receiver)

		if right then
			val leastPriority = hand.findLast(!prev.state.deck(_).clued).getOrElse(-1)
			newlyTouched.minBy(o => if o == leastPriority then 99 else o)
		else
			val leastPriority = hand.find(!prev.state.deck(_).clued).getOrElse(-1)
			newlyTouched.maxBy(o => if o == leastPriority then -99 else o)

	else
		newlyTouched.maxOption.get

def refPlay(ctx: ClueContext, right: Boolean = false): (ClueInterp, RefSieve) =
	val ClueContext(prev, game, action) = ctx
	val (common, state) = (game.common, game.state)
	val clueTarget = action.receiver
	val hand = state.hands(clueTarget)
	val newlyTouched = action.orders.filter(o => state.deck(o).clued && !prev.state.deck(o).clued)

	val focus = determineFocus(ctx, push = true, right)
	val target = if right then
		newlyTouched.map(common.refer(prev, hand, _, left = false)).min
	else
		newlyTouched.map(common.refer(prev, hand, _, left = true)).max

	if game.isBlindPlaying(target) then
		Log.info(s"targeting an already known playable!")
		(ClueInterp.Mistake, game)
	else if game.meta(target).status == CardStatus.CalledToDiscard then
		Log.info(s"targeting a card called to discard!")
		(ClueInterp.Mistake, game)
	else if game.state.deck(target).clued && game.common.thinksInverted(game.state, target) then
		Log.warn(s"orange colour clue focusing chop!")

		val newGame =
			game.withThought(target): t =>
				t.copy(inferred = t.inferred.intersect(game.state.trashSet), reset = true)
			.withMeta(target)(_.copy(status = CardStatus.DragToPlay, trash = true))
		(ClueInterp.Reveal, newGame)
	else
		targetPlay(ctx, target) match
			case res @ (ClueInterp.Mistake, _) => res
			case (interp, result) =>
				Log.info(s"ref play on ${state.names(clueTarget)}'s slot ${hand.indexOf(target) + 1} (focus $focus) infs ${result.common.strInfs(result.state, target)}")
				(interp, result)

def refDiscard(ctx: ClueContext): (ClueInterp, RefSieve) =
	val ClueContext(prev, game, action) = ctx
	val state = game.state
	val clueTarget = action.receiver
	val hand = state.hands(clueTarget)

	val focus = determineFocus(ctx, push = false)
	val targetIndex = hand.indexWhere: o =>
		val status = game.meta(o).status

		o < focus && !state.deck(o).clued && (status == CardStatus.None || status == CardStatus.ChopMoved)

	if targetIndex == -1 then
		if prev.common.thinksLocked(prev, action.giver) || prev.state.clueTokens == 8 then
			Log.info(s"rank stall!")
			(ClueInterp.Stall, game)
		else
			Log.highlight(Console.YELLOW, "lock!")

			val newGame = hand.foldLeft(game) { (acc, o) =>
				if prev.state.deck(o).clued then acc else
					acc.withMeta(o)(_.copy(status = CardStatus.ChopMoved, by = Some(action.giver)))
			}
			.withMeta(focus)(_.copy(focused = true))

			(ClueInterp.Lock, newGame)
	else
		val target = hand(targetIndex)
		Log.info(s"ref discard on ${state.names(clueTarget)}'s slot ${targetIndex + 1} (focus $focus)")

		val newGame = game
			.withMeta(target)(_.copy(
				status = CardStatus.CalledToDiscard,
				by = Some(action.giver))
			.reason(state.turnCount))
			.withMeta(focus)(_.copy(focused = true))

		(ClueInterp.Discard, newGame)

def targetPlay(ctx: ClueContext, targetOrder: Int): (ClueInterp, RefSieve) =
	val ClueContext(prev, game, action) = ctx
	val (common, state) = (game.common, game.state)
	val unknown = common.thoughts(targetOrder).id(infer = true, symmetric = true).isEmpty

	val focusPoss =
		for
			inf   <- common.thoughts(targetOrder).inferred if !state.isBasicTrash(inf) && visibleFind(state, common, inf, infer = true, excludeOrder = targetOrder).isEmpty
			conns <- connect(ctx, targetOrder, inf, unknown)
		yield
			RegularFP(inf, conns)

	Log.info(s"focus possibilities [${focusPoss.foldLeft(IdentitySet.empty)((a, fp) => a.union(fp.ids)).fmt(state)}]")

	val targetId = common.thoughts(targetOrder).id().orElse(state.deck(targetOrder).id())

	targetId match
		case Some(id) if !focusPoss.exists(_.ids.contains(id)) =>
			if action.giver == state.ourPlayerIndex then
				if !state.deck(targetOrder).clued && game.state.isInverted(id) then
					(ClueInterp.Discard, resolvePlay(ctx, targetOrder, focusPoss, targetId))
				else
					(if game.inEndgamePace && common.orderTrash(game, targetOrder) then ClueInterp.Stall else ClueInterp.Mistake, game)
			else
				Log.highlight(Console.YELLOW, s"finding own!")
				val conns = connect(ctx, targetOrder, id, unknown, findOwn = true)

				if conns.isEmpty then
					Log.warn(s"targeting an unplayable card!")
					(ClueInterp.Mistake, game)
				else
					val newFps = focusPoss :+ RegularFP(id, conns.get)
					(ClueInterp.Play, resolvePlay(ctx, targetOrder, newFps, targetId))

		case _ =>
			(ClueInterp.Play, resolvePlay(ctx, targetOrder, focusPoss, targetId))

def resolvePlay(ctx: ClueContext, targetOrder: Int, focusPoss: Seq[FocusPossibility], targetId: Option[Identity]): RefSieve =
	val ClueContext(prev, game, action) = ctx
	val state = game.state
	val ClueAction(giver, receiver, orders, _) = action
	val matchedFps = focusPoss.filter(fp => targetId.exists(fp.ids.contains))

	val initial = (game, Set[Int]())
	matchedFps.flatMap(_.connections).foldLeft(initial) { case ((acc, modified), conn) =>
		val order = conn.order
		val newGame = acc.withThought(order): t =>
			val newInferred = if modified.contains(order) then
				t.inferred.union(conn.ids)
			else
				t.inferred.intersect(conn.ids)
			t.copy(inferred = newInferred)
		.pipe: g =>
			conn match
				case f: FinesseConn =>
					g.withMeta(order):
						_.copy(status = if f.fKind == FinesseKind.Bluff then CardStatus.Bluffed else CardStatus.Finessed, by = Some(action.giver))
						.reason(state.turnCount)
						.signal(state.turnCount)
					.withThought(order)(_.copy(oldInferred = game.common.thoughts(order).inferred.toOpt))
				case _ => g
		(newGame, modified + order)
	}._1

	.pipe: g =>
		g.copy(
			waiting = g.waiting :++ focusPoss.collect:
				case fp if fp.connections.nonEmpty => RegularWC(
					fp.connections,
					giver,
					receiver,
					g.state.turnCount,
					targetOrder,
					fp.ids.head,
					symmetric = targetId.exists(!fp.ids.contains(_))
				)
		)

	.withThought(targetOrder): t =>
		val poss = focusPoss.foldLeft(IdentitySet.empty)((a, fp) => a.union(fp.ids))
		t.copy(
			inferred = t.inferred.intersect(poss),
			infoLock = t.possible.intersect(poss).toOpt
		)

	.when(_ => !matchedFps.exists(_.isBluff)):
		_.withMeta(targetOrder): m =>
			m.copy(
				focused = m.focused || orders.contains(targetOrder),
				status = if prev.state.deck(targetOrder).clued then CardStatus.CalledToPlay else CardStatus.DragToPlay,
				by = Some(action.giver))
			.reason(game.state.turnCount)
			.signal(game.state.turnCount)

def interpret2pLockedClue(ctx: ClueContext): (ClueInterp, RefSieve) =
	val ClueContext(prev, game, action) = ctx
	val state = game.state
	val ClueAction(giver, receiver, orders, clue) = action

	val lhPtd = state.hands(receiver).find(!game.isSaved(_))
	val prevTrash = game.common.thinksTrash(game, receiver)

	def writeLhPtd(g: RefSieve) =
		lhPtd.fold(g): order =>
			Log.info(s"writing locked hand ptd for $order")
			g.withMeta(order):
				_.copy(status = CardStatus.PermissionToDiscard, by = Some(giver))
					.reason(state.turnCount)
					.signal(state.turnCount)

	Log.info(s"interpreting locked clue!")

	if clue.kind == ClueKind.Rank then
		if prevTrash.nonEmpty then
			Log.info(s"target had previous trash $prevTrash, rank stall")
			(ClueInterp.Stall, game)
		else if orders.exists(!prev.state.deck(_).clued) then
			refDiscard(ctx)	match
				case (ClueInterp.Stall, _) => (ClueInterp.Stall, writeLhPtd(game))
				case x => x
		else
			(ClueInterp.Stall, writeLhPtd(game))
	else
		val slot1 = state.hands(receiver).head

		game.cond(_ => orders.contains(slot1)) { g =>
			val newGame = g.withThought(slot1): t =>
				val delayedPlays = game.common.hypoStacks.zipWithIndex.map((stack, suitIndex) => Identity(suitIndex, stack + 1)).filter(state.isUseful)
				t.copy(inferred = t.inferred.intersect(delayedPlays))
			.withMeta(slot1):
				_.copy(status = CardStatus.CalledToPlay, by = Some(giver))
					.reason(state.turnCount)
					.signal(state.turnCount)

			Log.info(s"slot 1 play on $slot1, new infs [${newGame.common.strInfs(newGame.state, slot1)}]")

			(ClueInterp.Play, newGame)
		} {
			(ClueInterp.Stall, _)
		}
		.cond((_, g) => g.common.thinksTrash(game, receiver).nonEmpty) { (i, g) =>
			Log.info(s"target had previous trash $prevTrash, colour stall")
			(i, g)
		} { (i, g) =>
			(i, writeLhPtd(g))
		}

def unacceptableClue(prev: RefSieve, game: RefSieve, action: ClueAction): Boolean =
	val (common, state) = (game.common, game.state)
	val ClueAction(giver, receiver, orders, clue) = action

	val (newTouched, _, _) = elimResult(prev, game, game.state.hands(receiver), orders)
	val (badTouch, trash, _) = badTouchResult(prev, game, action)
	val (_, playables) = playablesResult(prev, game)

	val newPlayables = state.heldOrders.filter: o =>
		game.gainedStatus(game, o, CardStatus.CalledToPlay) ||
		game.gainedStatus(game, o, CardStatus.Finessed) ||
		(game.gainedStatus(game, o, CardStatus.DragToPlay) && !state.isInverted(o)) ||
		(game.gainedStatus(game, o, CardStatus.CalledToDiscard) && state.isInverted(o))

	val badPlayable = newPlayables.find: o =>
		!state.isInverted(o) &&
		!(game.me.hypoPlays.contains(o) || (prev.inEndgamePace && state.deck(o).id().exists(state.isPlayable)))

	badPlayable match
		case Some(badPlay) =>
			Log.warn(s"clue ${clue.fmt(state, receiver)} results in ${state.logId(badPlay)} ${badPlay} looking playable! ${game.me.hypoPlays.fmt}")
			return true
		case None => ()

	game.lastMove match
		case Some(ClueInterp.Play) if playables.isEmpty && !prev.inEndgamePace =>
			Log.warn(s"clue ${clue.fmt(state, receiver)} looks like ref play but gets no playables!")
			true
		case Some(ClueInterp.Reveal) if playables.isEmpty && trash.nonEmpty && trash.forall(state.deck(_).clued) =>
			Log.warn(s"clue ${clue.fmt(state, receiver)} only reveals new trash but isn't a trash push!")
			true
		case Some(i) if i != ClueInterp.Fix && badTouch.nonEmpty && newTouched.forall(badTouch.contains) && playables.isEmpty =>
			Log.warn(s"clue ${clue.fmt(state, receiver)} only bad touches and gets no playables! ${common.hypoPlays.fmt}")
			true
		case _ => false

def interpClue(_prev: RefSieve, _game: RefSieve, action: ClueAction): (ClueInterp, RefSieve) =
	val state = _game.state
	val ClueAction(giver, receiver, orders, clue) = action
	val newlyTouched = orders.filter(!_prev.state.deck(_).clued)

	val (prev, game) = if state.numPlayers > 2 then (_prev, _game.elim()) else
		orders.foldLeft((_prev, _game.elim())): (acc, o) =>
			val (prev, game) = acc
			// Remove PTD/CTD on clued cards that are not 1s/2s
			val removePtd =
				state.deck(o).clued &&
				(prev.meta(o).status == CardStatus.PermissionToDiscard || prev.meta(o).status == CardStatus.CalledToDiscard) &&
				!game.common.thoughts(o).id().exists(id => id.rank == 1 || id.rank == 2) &&
				!game.common.thoughts(o).possible.forall(id => id.rank == 1 || id.rank == 2)

			if removePtd then
				Log.highlight(Console.CYAN, s"revoking ptd from $o")
				(prev.withMeta(o)(_.copy(status = CardStatus.None)), game.withMeta(o)(_.copy(status = CardStatus.None)))
			else
				acc

	val ctx = ClueContext(prev, game, action)

	if state.numPlayers == 2 && game.common.thinksLocked(game, giver) then
		return interpret2pLockedClue(ctx)

	val fix = checkFix(prev, game, action).isInstanceOf[FixResult.Normal]
	val trashPush = !fix && newlyTouched.forall(game.common.orderKt(game, _))

	val intent = determineFocus(ctx, push = false)

	if !fix && !trashPush then
		distributionClue(prev, game, action, intent) match
			case Some(ids) =>
				val newGame = game.withThought(intent): t =>
					t.copy(
						inferred = t.inferred.intersect(ids),
						reset = false
					)
				return (ClueInterp.Distribution, newGame)
			case None => ()

	val prevPlayables = prev.common.thinksPlayables(prev, receiver)
	val prevLoaded = prev.common.thinksLoaded(prev, receiver)
	val stalling = prev.common.thinksLocked(prev, giver) || prev.state.clueTokens == 8

	val noInfo = state.numPlayers == 2 && !stalling && !game.inEndgamePace && orders.forall: o =>
		prev.common.thoughts(o).possible == game.common.thoughts(o).possible

	if noInfo then
		if prev.common.hypoPlays.contains(intent) && game.common.thoughts(intent).possible.intersect(state.trashSet).nonEmpty then
			val badFix = giver == state.ourPlayerIndex && !game.me.orderTrash(game, intent)
			val interp = if badFix then ClueInterp.Mistake else ClueInterp.Fix

			val newGame = game.withThought(intent)(t => t.copy(inferred = t.possible.intersect(state.trashSet)))
				.withMeta(intent)(_.copy(trash = true))

			return (interp, newGame)

		// No-Info Double Bluff
		return game.findFinesse(action.receiver) match
			case Some(f1) =>
				def validNI(o1: Int, o2: Int) =
					val valid = for
						id1 <- state.deck(o1).id()
						id2 <- state.deck(o2).id()
					yield
						state.isPlayable(id1) &&
						(state.isPlayable(id2) || id1.next.contains(id2))

					valid.forall(x => x)

				game.findFinesse(action.receiver, FastBitSet.single(f1)) match
					case Some(f2) =>
						Log.info(s"no-info double bluff on $f1 and $f2!")
						val interp = if validNI(f1, f2) then ClueInterp.Play else ClueInterp.Mistake

						val newGame = game
							.withMeta(f1)(_.copy(status = CardStatus.DragToPlay).reason(state.turnCount).signal(state.turnCount))
							.withMeta(f2)(_.copy(status = CardStatus.DragToPlay).reason(state.turnCount).signal(state.turnCount))

						(interp, newGame)
					case None =>
						val interp = if validNI(f1, orders.max) then ClueInterp.Play else ClueInterp.Mistake
						val newGame = game
							.withMeta(f1)(_.copy(status = CardStatus.DragToPlay).reason(state.turnCount).signal(state.turnCount))
							.withMeta(orders.max)(_.copy(status = CardStatus.DragToPlay).reason(state.turnCount).signal(state.turnCount))

						(interp, newGame)
			case None =>
				(ClueInterp.Mistake, game)

	val orangeFix = clue.kind == ClueKind.Colour &&
		state.variant.colourableSuits(clue.value).inverted &&
		orders.exists(o => prevPlayables.contains(o) && !prev.players(receiver).thinksInverted(prev.state, o))

	if orangeFix then
		Log.info(s"orange fix!")
		return (ClueInterp.Fix, game)

	lazy val focus = determineFocus(ctx, push = trashPush || clue.kind == ClueKind.Colour)
	lazy val cluedGame = game.withMeta(focus)(_.copy(focused = true)).elim()

	lazy val newPlayables = cluedGame.common.thinksPlayables(cluedGame, receiver).filter(!prevPlayables.contains(_))
	lazy val loaded = cluedGame.common.thinksLoaded(cluedGame, receiver)

	if !fix && prevLoaded then
		if newlyTouched.nonEmpty then		// Loaded ref play
			if clue.kind == ClueKind.Rank && stalling then
				Log.info("rank stall!")
				(ClueInterp.Stall, game)
			else if state.numPlayers == 2 && clue.kind == ClueKind.Colour && prevPlayables.nonEmpty then
				targetPlay(ctx, orders.max)
			else if !trashPush && clue.isEq(ClueKind.Rank, 1) then
				Log.info(s"reordering 1s!")
				(ClueInterp.Reveal, game)
			else
				refPlay(ctx, right = clue.kind == ClueKind.Rank && !trashPush)

		else if stalling then
			Log.info("fill-in stall!")
			(ClueInterp.Stall, game)

		else	// Loaded reclue
			targetPlay(ctx, orders.max)

	else if newlyTouched.isEmpty then
		if loaded then
			Log.info(s"revealed a safe action, not continuing")

			val newGame = newPlayables.foldLeft(game): (acc, p) =>
				acc.withMeta(p)(_.signal(state.turnCount))

			(ClueInterp.Reveal, newGame)

		else if stalling then
			Log.info("fill-in stall!")
			(ClueInterp.Stall, game)

		else	// Reclue
			targetPlay(ctx, orders.max)

	else if newPlayables.isEmpty && trashPush then
		Log.info(s"trash push!")
		refPlay(ctx)

	else if fix || (loaded && !(clue.kind == ClueKind.Colour && newPlayables.forall(newlyTouched.contains))) then
		if newPlayables.nonEmpty && newPlayables.forall(state.deck(_).id().exists(!state.isPlayable(_))) then
			Log.warn(s"clue makes unplayable cards $newPlayables look playable! (prev $prevPlayables)")
			(ClueInterp.Mistake, game)
		else
			Log.info(s"revealed a safe action${if fix then " (fix)" else ""}, not continuing")

			val newGame = cluedGame
				.when(_ => !fix && clue.kind == ClueKind.Rank && newPlayables.forall(newlyTouched.contains)): g =>
					// Playable rank clue
					val focus = newlyTouched.max
					g.withMeta(focus)(_.copy(focused = true))
				.pipe: g =>
					newPlayables.foldLeft(g): (acc, p) =>
						acc.withMeta(p)(_.signal(state.turnCount))

			(if fix then ClueInterp.Fix else ClueInterp.Reveal, newGame)

	else if clue.kind == ClueKind.Colour then
		refPlay(ctx)

	else
		refDiscard(ctx)
