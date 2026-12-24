package scala_bot.hgroup

import scala_bot.basics._
import scala_bot.utils._
import scala_bot.logger.Log

import scala_bot.utils.playersUntil

enum UpdateResult:
	case Remove
	case Complete
	case Keep
	case Advance(nextIndex: Int, skipped: Boolean = false)
	case Demonstrated(nextIndex: Option[Int], skipped: Boolean = false)
	case AmbiguousPassback
	case SelfPassback

def checkRevealLayer(prev: HGroup, game: HGroup, action: ClueAction) =
	val state = game.state
	val ClueAction(giver, receiver, _, clue) = action

	val revealed = state.hands(receiver).find: o =>
		val status = prev.meta(o).status

		(!prev.state.deck(o).clued && (status == CardStatus.Finessed || status == CardStatus.GentlemansDiscard)) &&
		!prev.common.thoughts(o).reset &&
		game.common.thoughts(o).reset

	// If revealed a layered finesse, replay with this future knowledge
	revealed.flatMap: o =>
		Log.highlight(Console.CYAN, s"revealed additional information about $o! (expected ${prev.common.strInfs(state, o)})")
		game.copy(
			future = game.future.updated(o, game.common.thoughts(o).possible)
		)
		.replay(state.deck(o).turnDrawn)
		.toOption

def stompedWc(prev: HGroup, game: HGroup, action: Action, wc: WaitingConnection) =
	action.matchesP:
		case action @ ClueAction(giver, _, _, _) if wc.receiver != giver =>
			val focus = game.determineFocus(prev, action).focus

			wc.connections.exists: conn =>
				!(conn.hidden && conn.reacting == giver) &&	{	// Allow a hidden player to stomp, since they don't know
					conn.ids.forall(game.state.deck(focus).id().contains) || {
						wc.isBlindTrashFinesse &&
						game.waiting.exists: w =>
							w.turn == game.state.turnCount &&
							!w.symmetric &&
							w.connections.existsM:
								case f: FinesseConn => f.order == conn.order
					}
				}

def unplayableAlt(game: HGroup, action: Action, wc: WaitingConnection) =
	val (order, reacting) = (wc.currConn.order, wc.currConn.reacting)

	game.waiting.find: w =>
		w != wc && w.focus == wc.focus &&
		// We can't defer if we know that this finesse is symmetric
		!(w.symmetric && reacting == game.state.ourPlayerIndex) &&
		// We can only allow a defer if the reacting player has to wait for someone else, or they already tried to play
		(w.currConn.reacting != reacting || action.isInstanceOf[PlayAction]) &&
		w.connections.exists: conn =>
			conn.order == order &&
			conn.ids.exists: i =>
				!game.state.isPlayable(i) ||
				action.matchesP:
					case PlayAction(_, _, Some(id)) => i.prev.contains(id)

private def revert(g: HGroup, order: Int, ids: List[Identity], forceReset: Boolean = false) =
	val newInferred = g.common.thoughts(order).inferred.difference(ids)
	// Log.info(s"reverting, removing ${ids.map(g.state.logId)} from $order: now [${newInferred.fmt(g.state)}]")

	if newInferred.isEmpty || forceReset then
		g.withThought(order): t =>
			t.copy(
				inferred = t.oldInferred.mapO(_.intersect(t.possible)).getOrElse(t.possible),
				oldInferred = IdentitySetOpt.empty,
				infoLock = IdentitySetOpt.empty
			)
		.withMeta(order)(_.copy(status = CardStatus.None, hidden = false))
		.withXMeta(order)(_.copy(fStatus = Nil))
	else
		g.withThought(order)(_.copy(inferred = newInferred))

def refreshWCs(prev: HGroup, game: HGroup, action: Action, beforeClueInterp: Boolean = false, elim: Boolean = true, hypo: Option[Int] = None): HGroup =
	case class Struct(
		newGame: HGroup = game.copy(waiting = Nil),
		wcs: Vector[WaitingConnection] = Vector.empty,
		toRemove: Vector[Connection] = Vector.empty,
		remFocuses: Set[Int] = Set.empty,
		demos: Vector[WaitingConnection] = Vector.empty
	)

	if game.waiting.isEmpty then
		return game

	val Struct(newGame, newWCs, toRemove, remFocuses, demos) = game.waiting.foldLeft(Struct()) { case (struct, wc) =>
		val conns = wc.connections
		val res =
			// Do not allow the hypo'ing player to resolve wcs on themselves
			// Do not refresh wcs that were just generated this turn
			if hypo.contains(wc.receiver) || wc.turn == game.state.turnCount then
				UpdateResult.Keep
			else
				updateWc(prev, game, action, wc, struct.toRemove, beforeClueInterp)

		res match
			case UpdateResult.Keep =>
				struct.copy(wcs = struct.wcs :+ wc)

			case UpdateResult.Advance(nextIndex, skipped) =>
				struct.copy(
					wcs = struct.wcs :+ wc.withConnections(conns.drop(nextIndex)),
					toRemove = struct.toRemove :++ (if !skipped then struct.toRemove else conns.take(nextIndex)),
				)

			case UpdateResult.AmbiguousPassback =>
				struct.copy(wcs = struct.wcs :+ wc.asInstanceOf[RegularWC].copy(ambiguousPassback = true))

			case UpdateResult.SelfPassback =>
				struct.copy(wcs = struct.wcs :+ wc.asInstanceOf[RegularWC].copy(selfPassback = true))

			case UpdateResult.Demonstrated(nextIndex, skipped) =>
				val isBluff = wc.currConn.matchesP { case f: FinesseConn if f.isBluff => true }

				struct.copy(
					wcs = if isBluff then struct.wcs else nextIndex.fold(struct.wcs)(i => struct.wcs :+ wc.withConnections(conns.drop(i))),
					toRemove = struct.toRemove :++ (if !skipped then struct.toRemove else nextIndex.fold(conns)(conns.take)),
					demos = struct.demos :+ nextIndex.fold(wc)(i => wc.withConnections(conns.drop(i)))
				)
			case UpdateResult.Remove =>
				if hypo.isDefined then struct else
					struct.copy(
						toRemove = struct.toRemove :++ wc.inferences.toList.map(PromptConn(-1, wc.focus, _)) :++ (if wc.symmetric || wc.ambiguousSelf then Nil else conns),
						remFocuses = struct.remFocuses + wc.focus
					)
			case UpdateResult.Complete => struct
	}

	val demoIds = demos.foldLeft(Map.empty[Int, IdentitySet]): (acc, wc) =>
		val order = wc.focus
		acc + (order -> (acc.getOrElse(order, IdentitySet.empty).union(wc.inferences)))

	val (retainWCs, nonDemoedWCs) = newWCs.partition: wc =>
		demoIds.get(wc.focus).isEmpty || demos.contains(wc)
		// demoIds.get(wc.focus).forall(_.intersect(wc.inferences).nonEmpty)

	demoIds.foldLeft(newGame) { case (acc, (order, ids)) =>
		acc.withThought(order): t =>
			val newInferred = t.inferred.intersect(ids)
			t.copy(
				inferred = newInferred,
				infoLock = newInferred.toOpt
			)
		.when(_.xmeta(order).fStatus.nonEmpty):
			_.withXMeta(order)(_.copy(fStatus = Nil))
	}
	.pipe: g =>
		demos.foldLeft(g): (acc, wc) =>
			if wc.ambiguousSelf then acc else
				acc.when(_ => wc.connections(0).hidden): ac =>
					// Demonstrating a hidden connection means they must play all the hidden cards + the actual one
					val nonHiddenIndex = wc.connections.indexWhere(!_.hidden)
					(1 to nonHiddenIndex).foldLeft(ac): (a, i) =>
						a.withXMeta(wc.connections(i).order)(_.copy(fStatus = Nil))
				.pipe: acc =>
					// Check if PossiblyOn status needs to be removed
					wc.connections.foldLeft(acc): (ac, conn) =>
						if ac.xmeta(conn.order).fStatus.isEmpty then ac else
							val stillMaybeFinessed = retainWCs.exists: w =>
								w.focus == wc.focus &&
								w.turn == wc.turn &&
								!w.connections.existsM:
									case f: FinesseConn => f.order == conn.order

							if stillMaybeFinessed then ac else
								Log.highlight(Console.CYAN, s"removing PossiblyOn from ${conn.order} after demonstration!")
								ac.withXMeta(conn.order)(x => x.copy(fStatus = x.fStatus.filterNot(_.isInstanceOf[FStatus.PossiblyOn])))

	.pipe: g =>
		val allRemove = toRemove ++ nonDemoedWCs.filterNot(wc => wc.symmetric || wc.ambiguousSelf).flatMap(_.connections)
		allRemove.foldLeft(g): (acc, conn) =>
			conn match
				case p: PositionalConn => p.ambiguousOwn match
					case Some((order, poss)) if acc.meta(order).status != CardStatus.CalledToPlay && acc.common.thoughts(order).possible.intersect(acc.state.playableSet).nonEmpty =>
						Log.highlight(Console.CYAN, s"rewriting onto us! $order")
						acc.withThought(order): t =>
							t.copy(
								oldInferred = t.inferred.toOpt,
								inferred = t.inferred.intersect(poss),
							)
						.withMeta(order): m =>
							m.copy(
								status = CardStatus.CalledToPlay,
								focused = true
							)
					case _ => acc
				case _ =>
					val shared = !conn.matchesP { case f: FinesseConn => f.isBluff } && retainWCs.exists: wc =>
						(wc.focus == conn.order && conn.ids.forall(wc.inferences.contains)) ||
						(wc.connections.exists(c => c.order == conn.order && c.ids.length == conn.ids.length && c.ids.forall(conn.ids.contains)))

					if shared || conn.isInstanceOf[KnownConn] || conn.isInstanceOf[PlayableConn] then
						acc
					else
						revert(acc, conn.order, conn.ids, forceReset = conn.matchesP { case f: FinesseConn => f.bluff })
	.pipe: g =>
		val (accGame, disambiguatedWcs) = remFocuses.foldLeft((g, List.empty[WaitingConnection])): (acc, focus) =>
			val (currGame, disambiguatedWcs) = acc
			val sameFocusWcs = retainWCs.filter(_.focus == focus)

			(if sameFocusWcs.nonEmpty && sameFocusWcs.forall(wc => wc.symmetric || wc.ambiguousSelf) then
				val turn = sameFocusWcs.head.turn
				val action = currGame.state.actionList(turn).collectFirst { case a: ClueAction => a }.get

				// TODO: Only write the next-simplest connections, not all of them?
				val ambiguousWcs = sameFocusWcs.filter(_.ambiguousSelf)

				Log.error(s"assigning previously-ambiguous connections on $focus to ${ambiguousWcs.map(w => s"[${w.inferences.fmt(g.state)}]")}")
				val newFps = ambiguousWcs.map:
					case w: TrashFinesseWC =>
						TrashFinesseFP(w.inferences, w.connections, w.newlyTouched, symmetric = w.symmetric, needsBlindPlay = w.needsBlindPlay)
					case w: RegularWC =>
						RegularFP(w.inference, w.connections, symmetric = w.symmetric)
					case _: PositionalWC =>
						throw new Error("ambiguous positional wc??")

				val assigned = assignConns(currGame, action, newFps, focus, retroactive = true)
					.withThought(focus): t =>
						t.copy(inferred = t.possible.intersect(ambiguousWcs.foldLeft(IdentitySet.empty)((a, wc) => a.union(wc.inferences))))

				(assigned, disambiguatedWcs ++ ambiguousWcs)
			else
				// Check if any remaining WC's connections are now guaranteed (no longer PossiblyOn)
				val sameFocusInfs = sameFocusWcs.foldLeft(IdentitySet.empty)((a, wc) => a.union(wc.inferences))
				if sameFocusWcs.nonEmpty && currGame.common.thoughts(focus).inferred.difference(sameFocusInfs).isEmpty then
					val updated = sameFocusWcs.foldLeft(currGame): (g2, wc) =>
						wc.connections.foldLeft(g2): (ac, conn) =>
							if ac.xmeta(conn.order).fStatus.isEmpty then ac else
								val stillMaybeFinessed = sameFocusWcs.exists: w =>
									w.turn == wc.turn &&
									!w.connections.existsM:
										case f: FinesseConn => f.order == conn.order

								if stillMaybeFinessed then ac else
									Log.highlight(Console.CYAN, s"removing PossiblyOn from ${conn.order} after disambiguation!")
									ac.withXMeta(conn.order)(x => x.copy(fStatus = x.fStatus.filterNot(_.isInstanceOf[FStatus.PossiblyOn])))
					(updated, disambiguatedWcs)
				else
					acc
			)

			.pipe: (g2, newDisambiguated) =>
				val revertedTrashFinesse = game.waiting.collectFirst:
					case w: TrashFinesseWC if w.focus == focus &&
						!sameFocusWcs.existsM { case w: TrashFinesseWC => !w.symmetric || w.receiver == game.state.ourPlayerIndex } => w

				revertedTrashFinesse.fold(g2): wc =>
					wc.newlyTouched.foldLeft(g2): (acc, o) =>
						acc.withMeta(o)(_.copy(trash = false))
							.withThought(o)(t => t.copy(inferred = t.possible, infoLock = IdentitySetOpt.empty))
					.pipe: g3 =>
						game.state.hands(wc.receiver).foldLeft(g3): (a, o) =>
							if a.meta(o).cm && a.meta(o).reasoning.headOption.contains(wc.turn) then
								a.withMeta(o)(_.copy(status = CardStatus.None))
							else
								a
				.pipe: g3 =>
					(g3, newDisambiguated)

		val newWcs = retainWCs.map:
			case w: RegularWC if disambiguatedWcs.contains(w) => w.copy(ambiguousSelf = false)
			case w => w
		.toList

		accGame.state.heldOrders.foldLeft(accGame): (g, o) =>
			if !g.xmeta(o).fStatus.exists(_.isInstanceOf[FStatus.ProvingTrashTo]) then g else
				g.withXMeta(o): x =>
					x.copy(fStatus = x.fStatus.filter:
						case FStatus.ProvingTrashTo(to) =>
							newWcs.exists: w =>
								!w.symmetric && !w.ambiguousSelf &&
								w.isBlindTrashFinesse &&
								w.receiver == to &&
								w.connections.exists(_.order == o)
						case _ => true
					)
		.copy(waiting = newWcs)
	.when(_ => elim):
		_.elim(except = hypo, skipHypoStacks = hypo.isDefined)

def updateWc(prev: HGroup, game: HGroup, action: Action, wc: WaitingConnection, toRemove: Vector[Connection], beforeClueInterp: Boolean): UpdateResult =
	if wc.connections.isEmpty then
		return UpdateResult.Complete

	val state = game.state
	val reacting = wc.currConn.reacting

	if !beforeClueInterp then
		Log.info(s"waiting for connecting ${wc.currConn.ids.map(state.logId).mkString(",")} (${wc.currConn.order}) ${wc.currConn.kind} for [${wc.inferences.fmt(state)}] (${wc.focus})${if wc.symmetric then " (symmetric)" else ""}${if wc.ambiguousSelf then " (ambiguous self)" else ""}")

	val impossibleConn = wc.connections.find:
		case p: PlayableConn if p.linked.nonEmpty =>	// For playable conns, all linked cards must be impossible
			p.linked.forall(game.common.thoughts(_).possible.intersect(p.ids).isEmpty)
		case f: FinesseConn if f.inverted =>
			game.common.thoughts(f.order).possible.intersect(state.trashSet.union(f.ids)).isEmpty
		case f: FinesseConn if f.isBluff =>
			game.common.thoughts(f.order).possible.intersect(prev.state.playableSet).isEmpty
		case conn =>
			game.common.thoughts(conn.order).possible.intersect(conn.ids).isEmpty

	lazy val impossibleFocus = wc.connections.headOption.forall(!_.isInstanceOf[PositionalConn]) &&
		!(wc.isInstanceOf[TrashFinesseWC] && !state.hands(wc.receiver).contains(wc.focus)) &&
		wc.inferences.nonEmpty &&
		game.common.thoughts(wc.focus).possible.intersect(wc.inferences).isEmpty

	if !prev.state.hands(reacting).contains(wc.currConn.order) then
		// Extra wc that wasn't removed
		Log.warn(s"removing extra wc [${wc.inferences.fmt(state)}] (${wc.currConn.order}) ${prev.state.hands(reacting)} ${state.names(reacting)}")
		UpdateResult.Remove

	else if impossibleConn.isDefined then
		val c = impossibleConn.get
		Log.warn(s"future connection depends on ${c.order} having ids ${c.ids.map(state.logId).mkString(",")}, removing")
		UpdateResult.Remove

	else if impossibleFocus then
		Log.warn(s"connection depends on focus ${wc.focus} having ids [${wc.inferences.fmt(state)}], removing")
		UpdateResult.Remove

	else if stompedWc(prev, game, action, wc) then
		Log.warn(s"connection was clued directly, cancelling")
		UpdateResult.Remove

	else if (wc.ambiguousSelf && wc.currConn.reacting == state.ourPlayerIndex) || beforeClueInterp then
		UpdateResult.Keep

	else if otherPlay(game, action, wc) then
		Log.highlight(Console.CYAN, s"${state.names(action.playerIndex)} played connecting card, continuing")
		resolveOtherPlay(game, wc)

	// The turn we were waiting for
	else if action.playerIndex == reacting then
		if state.hands(reacting).contains(wc.currConn.order) then
			lazy val altWc = unplayableAlt(game, action, wc)

			if toRemove.exists(r => r.order == wc.currConn.order && r.ids.forall(wc.currConn.ids.contains)) then
				Log.highlight(Console.CYAN, s"previously removed ${wc.currConn.order} (${wc.currConn.ids.map(state.logId).mkString}), removing")
				UpdateResult.Remove
			else if altWc.isDefined then
				Log.highlight(Console.CYAN, s"not all possibilities playable ${game.state.logConns(altWc.get.connections)}, waiting")
				UpdateResult.Keep
			else
				resolveRetained(prev, game, action, wc)
		else
			action match
				case PlayAction(_, order, _) =>
					resolvePlayed(game, wc, order)

				case d: DiscardAction if d.failed || wc.currConn.matchesP { case f: FinesseConn => f.inverted } =>
					resolvePlayed(game, wc, d.order)

				case DiscardAction(playerIndex, order, _, failed) =>
					Log.highlight(Console.YELLOW, s"waiting card ${state.logId(wc.currConn.order)} discarded?? ${prev.chop(playerIndex)}")

					if prev.chop(playerIndex).contains(order) && !wc.currConn.matchesP { case f: FinesseConn => f.certain } then
						UpdateResult.Remove
					else
						// Will be updated when the dc is interpreted
						UpdateResult.Keep

				case _ =>
					throw new Error("impossible")
	else
		UpdateResult.Keep

def otherPlay(game: HGroup, action: Action, wc: WaitingConnection) =
	val thought = game.me.thoughts(wc.currConn.order)
	val ids = wc.currConn.ids

	// The card needs to match our thoughts as well as the hypothesized identity in the connection
	action.matchesP { case PlayAction(_, order, id) =>
		id.exists: i =>
			order != wc.currConn.order &&
			thought.matches(i, infer = true, assume = true) &&
			ids.length == 1 && ids.contains(i)
	} &&
	// currConn.ids.length == 1 &&
	// thought.matches(currConn.ids.head, infer = true) &&
	!wc.currConn.hidden &&	// Don't advance if the real connection is layered, because that player won't skip
	!wc.currConn.isBluff	// Someone else can't play into a bluff

def resolveOtherPlay(game: HGroup, wc: WaitingConnection) =
	val nextIndex = wc.withConnections(wc.connections.drop(1)).getNextIndex(game.state)

	if wc.currConn.isInstanceOf[FinesseConn] then // || game.level < Level.IntermediateFinesses
		UpdateResult.Demonstrated(nextIndex.map(_ + 1), skipped = true)
	else
		nextIndex.fold(UpdateResult.Complete): i =>
			UpdateResult.Advance(i + 1, skipped = true)

def resolveRetained(prev: HGroup, game: HGroup, action: Action, wc: WaitingConnection): UpdateResult =
	val state = game.state
	val (reacting, connOrder) = (wc.currConn.reacting, wc.currConn.order)
	val name = state.names(reacting)

	val newFinesseQueued = wc.connections.find: conn =>
		conn.isInstanceOf[FinesseConn] &&
		state.hands(conn.reacting).exists: o =>
			// A newer finesse exists on this player that is not part of the same suit.
			game.isBlindPlaying(o) &&
			game.xmeta(o).turnFinessed.exists(t => game.xmeta(conn.order).turnFinessed.exists(t > _)) &&
			!game.common.thoughts(o).inferred.exists(_.suitIndex == conn.ids.head.suitIndex)

	val unplayableWcs = prev.waiting.filter: w =>
		w.turn <= wc.turn &&
		w.connections.exists: conn =>
			conn.order == connOrder &&
			conn.ids.exists: i =>
				state.isUseful(i) && !prev.state.isPlayable(i)

	if unplayableWcs.nonEmpty then
		Log.info(s"$name didn't play into unplayable ${wc.currConn.kind}: ${unplayableWcs.map(w => s"[${w.inferences.fmt(state)}] ${w.connections.find(_.ids.exists(i => state.isUseful(i) && !prev.state.isPlayable(i))).map(_.ids.map(state.logId))}")}")
		return UpdateResult.Keep

	val hiddenWc = if wc.currConn.isBluff then None else game.waiting.find: wc =>
		// This is a hidden connection that is not currently revealed
		wc.connections.nonEmpty && wc.connections.tail.exists(c => c.order == connOrder && c.hidden)

	if hiddenWc.nonEmpty then
		Log.info(s"hidden connection as part of ${state.logConns(hiddenWc.get.connections)}")
		return UpdateResult.Keep

	// val discarded = game.lastActions(reacting).exists(_.isInstanceOf[DiscardAction]) &&
	// 	game.dcStatus == DcStatus.None && newFinesseQueued.isEmpty

	// if (discarded)
	// 	Log.info(s"discarded with a waiting connection, removing ${state.logId(wc.inference)}")
	// 	// Does this need to be a rewind instead?
	// 	return UpdateResult.Remove

	val missedReaction = newFinesseQueued.isDefined ||
		wc.currConn.matchesP:
			case c: KnownConn => game.isBlindPlaying(c.order) || (!state.deck(wc.focus).clued && prev.isBlindPlaying(wc.focus))
			case _: PlayableConn => !state.deck(wc.focus).clued && prev.isBlindPlaying(wc.focus)
			case _: FinesseConn => true
			case _: PromptConn => game.lastActions(reacting).matchesP:
				case Some(_: ClueAction) => game.lastMove == Some(ClueInterp.Stall)
				case Some(_: DiscardAction) => true
			case _: PositionalConn => true

	if !missedReaction then
		return UpdateResult.Keep

	val olderUnplayableFinesse =
		game.level >= Level.IntermediateFinesses &&
		wc.currConn.isInstanceOf[FinesseConn] &&
		state.hands(reacting).zipWithIndex.exists: (o, i) =>
			o < connOrder &&
			!{
				state.deck(o).clued ||
				state.hands(reacting).drop(i).forall(state.deck(_).clued)
			} &&
			game.isBlindPlaying(o) &&
			game.xmeta(o).turnFinessed.exists(_ < wc.turn) &&
			game.common.thoughts(o).inferred.exists: i =>
				state.isUseful(i) && !state.isPlayable(i)

	if olderUnplayableFinesse then
		Log.info(s"allowing $name to clue, need to wait for unplayable older finesse")
		return UpdateResult.Keep

	action match
		case _: ClueAction =>
			if wc.currConn.isInstanceOf[PromptConn] && game.lastMove.exists(m => m != ClueInterp.Mistake && m != ClueInterp.Stall) then
				Log.info(s"allowing $name to defer a prompt by giving a useful clue ${game.lastMove.get}")
				return UpdateResult.Keep

			if game.level >= Level.IntermediateFinesses && game.importantAction(reacting) then
				if wc.currConn.isPossiblyBluff then
					Log.highlight(Console.CYAN, s"$name not allowed to defer a potential bluff")
					return UpdateResult.Remove
				else
					Log.info(s"allowing $name to defer a finesse for an important clue")
					return UpdateResult.Keep

			if wc.currConn.isInstanceOf[PositionalConn] then
				Log.info(s"allowing $name to defer a positional by cluing!")
				return UpdateResult.Keep

		case PlayAction(_, order, _) =>
			if game.isBlindPlaying(order) then
				if game.xmeta(order).turnFinessed.exists(_ < wc.turn) then
					Log.info(s"$name played into older finesse, continuing to wait")
					return UpdateResult.Keep

				if game.meta(connOrder).hidden && state.deck(connOrder).clued then
					Log.info(s"$name jumped ahead in layered finesse, continuing to wait")
					return UpdateResult.Keep
			// else
			// 	Log.info(s"$name played into something else, continuing")
			// 	return UpdateResult.Keep
		case DiscardAction(playerIndex, order, _, _) =>
			if wc.currConn.isInstanceOf[PositionalConn] && !prev.chop(playerIndex).contains(order) then
				Log.info(s"allowing $name to defer a positional by performing a positional!")
				return UpdateResult.Keep

		case _ => ()

	val passback = wc.currConn.matchesP:
		case f: FinesseConn =>
			lazy val nonHiddenConns = wc.connections.count: conn =>
				!conn.hidden &&
				!state.deck(conn.order).clued &&
				conn.reacting == wc.currConn.reacting

			!f.bluff &&
			!wc.isInstanceOf[TrashFinesseWC] &&
			reacting != state.ourPlayerIndex &&		// can't pass back to ourselves
			nonHiddenConns > 1 &&					// they need to play more than 1 card
			wc.inferences.forall(inf => nonHiddenConns == inf.rank - state.playStacks(inf.suitIndex) - 1) &&	// they have all required cards
			!f.ids.forall(state.isCritical) &&		// the id is not critical
			!f.ambiguousPassback

	if passback then
		Log.info(s"$name didn't play into ${wc.currConn.kind} but they need to play multiple non-hidden cards, passing back")
		return UpdateResult.AmbiguousPassback

	val allowableHesitation = if reacting != wc.receiver || wc.currConn.isBluff then None else
		// Find all waiting connections using this order OR self-identities, and merge their possible identities
		val linkedIds = (for
			w     <- game.waiting if w != wc && w.focus == wc.focus
			conns <- w.connections if conns.order == connOrder || conns.reacting == w.receiver
		yield
			conns.ids
		).flatten

		playersUntil(state.numPlayers, state.nextPlayerIndex(reacting), wc.giver).find: playerIndex =>
			game.findFinesse(playerIndex).exists: finesse =>
				linkedIds.exists(game.common.thoughts(finesse).inferred.contains)

	if allowableHesitation.isDefined then
		Log.highlight(Console.CYAN, s"${state.names(reacting)} didn't play but allowable hesitation on ${state.names(allowableHesitation.get)}")
		return UpdateResult.SelfPassback

	game.potentialClandestineWc(reacting, connOrder, wc) match
		case None => ()
		case Some(otherWc) =>
			Log.highlight(Console.CYAN, s"${state.names(reacting)} didn't play but potential clandestine finesse ${state.logConns(otherWc.connections, otherWc.inferences)}")
			return UpdateResult.Keep

	val cluedFinesse =
		wc.currConn.isInstanceOf[FinesseConn] &&
		state.deck(connOrder).clued &&
		game.common.thoughts(connOrder).inferred.forall(state.isPlayable)

	if cluedFinesse then
		Log.highlight(Console.CYAN, s"${state.names(reacting)} didn't play but clued and known playable!")
		return UpdateResult.Keep

	Log.highlight(Console.CYAN, s"$name didn't react with a waiting connection, removing [${wc.inferences.fmt(state)}]")
	UpdateResult.Remove

def resolvePlayed(game: HGroup, wc: WaitingConnection, play: Int): UpdateResult =
	val state = game.state

	Log.info(s"waiting card ${state.logId(play)} played")

	val nextIndex = wc.getNextIndex(state)

	val missedReaction = wc.currConn.matchesP:
		case _: FinesseConn => true
		case _: PromptConn => true

	lazy val stompedFinesse =
		val card = state.deck(wc.currConn.order)

		card.clued && card.clues.last.turn > wc.turn && (
			game.meta(wc.currConn.order).focused || (
				game.common.thinksPlayables(game, wc.currConn.reacting).isEmpty &&
				game.common.thoughts(wc.currConn.order).oldPossible.get.forall: i =>
					state.isPlayable(i) || card.matches(i, assume = true) || state.isBasicTrash(i)
			)
		)

	def hasNonBluffAlt(bluffFocus: Int, bluffTurn: Int, bluffOrder: Int): Boolean =
		val bluffInfs = game.waiting.foldLeft(IdentitySet.empty): (acc, w) =>
			if w.focus == bluffFocus && w.turn == bluffTurn && !w.symmetric && !w.ambiguousSelf &&
				w.currConn.matchesP({ case f: FinesseConn if f.isBluff => f.order == bluffOrder }) then
				acc.union(w.inferences)
			else
				acc
		game.common.thoughts(bluffFocus).inferred.difference(bluffInfs).nonEmpty

	lazy val overwritingBluffs = game.waiting.filter: w =>
		w.turn > wc.turn &&
		!w.symmetric && !w.ambiguousSelf &&
		w.currConn.matchesP:
			case f: FinesseConn if f.isBluff => f.order == wc.currConn.order

	lazy val overwritingFinesse = wc.currConn.isBluff && game.waiting.exists: w =>
		w.turn < wc.turn &&
		!w.symmetric && !w.ambiguousSelf &&
		w.currConn.isInstanceOf[FinesseConn] &&
		w.currConn.order == wc.currConn.order &&
		(w.getNextIndex(state).isDefined || hasNonBluffAlt(wc.focus, wc.turn, wc.currConn.order))

	if missedReaction then
		if wc.currConn.isInstanceOf[FinesseConn] && stompedFinesse then
			Log.info(s"connecting card was stomped on, not confirming finesse")

			if nextIndex.exists(wc.connections(_).reacting == wc.currConn.reacting) then
				Log.info(s"connection requires a self blind play, removing due to occam's razor")
				return UpdateResult.Remove

		else if wc.currConn.isInstanceOf[FinesseConn] && overwritingBluffs.nonEmpty then
			if nextIndex.isEmpty && !overwritingBluffs.exists(b => hasNonBluffAlt(b.focus, b.turn, b.currConn.order)) then
				Log.info(s"connecting card was overwritten by an unambiguous bluff, cancelling older finesse")
				return UpdateResult.Remove
			else
				Log.info(s"connecting card was overwritten by a bluff, not confirming finesse yet")

		else if wc.currConn.isInstanceOf[FinesseConn] && overwritingFinesse then
			Log.info(s"bluff card may belong to an older finesse, not confirming bluff yet")

		else if wc.currConn.isInstanceOf[PromptConn] || wc.currConn.isInstanceOf[FinesseConn] || game.level < Level.IntermediateFinesses then
			return UpdateResult.Demonstrated(nextIndex)

	nextIndex.fold(UpdateResult.Complete)(UpdateResult.Advance(_))
