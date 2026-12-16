package scala_bot.hgroup

import scala_bot.basics._
import scala_bot.lib.FastBitSet
import scala_bot.utils._
import scala_bot.logger.Log

def assignConns(game: HGroup, action: ClueAction, fps: Seq[FocusPossibility], focus: Int, ambiguousOwn: Seq[FocusPossibility] = Nil, retroactive: Boolean = false) =
	val state = game.state
	val ClueAction(giver, receiver, _, clue) = action

	/** Never a valid bluff target if the copy is clued. */
	def validTarget(id: Identity) =
		visibleFind(state, game.players(giver), id, excludeOrder = focus).forall(!game.isTouched(_))

	val bluffPlayables = fps.collect:
		case fp if fp.isBluff && fp.ids.exists(validTarget) => fp.connections.collect:
			case conn if conn.isInstanceOf[PlayableConn] => conn.order

	// 'Playable' cards used in every bluff connection
	val mustBluffPlayables = bluffPlayables.headOption.fold(Nil):
		_.filter(p => bluffPlayables.forall(_.contains(p)))

	// Don't assign symmetric/ambiguous/save connections
	val toAssign = fps.filterNot(fp => fp.symmetric || fp.ambiguous || fp.save || fp.complicated)
	val modified = scala.collection.mutable.Set.empty[Int]
	val shifted = scala.collection.mutable.Set.empty[Int]

	toAssign.foldLeft(game): (a, fp) =>
		val trashProofOrders =
			if !fp.trashFinesse || !fp.needsBlindPlay || receiver == state.ourPlayerIndex then
				FastBitSet.empty
			else
				val (_, orders) = fp.connections.zipWithIndex.foldLeftOpt((giver, FastBitSet.empty)):
					case ((lastPlayer, acc), (conn, i)) =>
						val valid = (i > 0 && fp.connections(i - 1).hidden && conn.reacting == lastPlayer) ||
							inBetween(state.numPlayers, conn.reacting, state.nextPlayerIndex(lastPlayer), receiver)
						if !valid then
							Left((lastPlayer, acc))
						else
							val nextAcc = conn match
								case f: FinesseConn => acc.incl(f.order)
								case _ => acc
							Right((conn.reacting, nextAcc))
				orders

		val connsToAssign = fp.connections.filter:
			case p: PlayableConn if fp.isBluff && !mustBluffPlayables.contains(p.order) => false
			case _ => true

		connsToAssign.foldLeft(a): (acc, conn) =>
			val connI = fp.connections.indexOf(conn)
			Log.info(s"assigning connection ${state.logConn(conn)}")
			val isBluff = conn.matchesP { case f: FinesseConn => f.bluff }

			val currPlayableIds = state.playableSet.filter(!acc.common.isTrash(acc, _, conn.order))

			val isUnknownPlayable = conn.matchesP:
				case c: KnownConn => game.common.thoughts(c.order).inferred.length > 1
				case c: PlayableConn => c.linked.length > 1

			val thought = acc.common.thoughts(conn.order)

			val newInferred =
				if conn.matchesP { case f: PlayableConn => f.insertingInto.isDefined } then
					thought.inferred.union(conn.ids)

				else if conn.hidden then
					IdentitySet.from(conn.ids)

				// else if isBluff then
				// 	thought.inferred.intersect(currPlayableIds)

				else if modified.contains(conn.order) then
					thought.inferred.union(conn.ids)

				else if game.meta(conn.order).status != CardStatus.Finessed && !isUnknownPlayable then
					IdentitySet.from(conn.ids)

				else
					thought.inferred

			val newGame = acc.withThought(conn.order): t =>
				t.copy(inferred = newInferred, oldInferred = t.oldInferred.orElse(t.inferred.toOpt))
			.pipe: g =>
				val idUncertain =
					conn.reacting == state.ourPlayerIndex &&
					!conn.matchesP:
						case f: FinesseConn => f.fKind == FinesseKind.Certain
					&& {
						val connected = FastBitSet.from(fp.connections.take(connI).map(_.order))

						def possiblyFinesse(id: Identity) =
							g.findFinesseId(state.ourPlayerIndex, id, connected).exists(g.me.thoughts(_).possible.contains(id))

						conn match
							case PlayableConn(_, _, id, linked, _, _) =>
								linked.length > 1 || possiblyFinesse(id)

							case PromptConn(reacting, order, id, _) =>
								g.common.findPrompt(g, reacting, id, connected.incl(order)).exists(g.me.thoughts(_).possible.contains(id)) ||
								possiblyFinesse(id)

							case FinesseConn(reacting, order, ids, _, _, _) =>
								ids.exists: i =>
									state.ourHand.exists(o => o < order && g.me.thoughts(o).possible.contains(i))

							case _ => false
					} &&
					// Playable in some other suit
					thought.possible.exists: i =>
						i.suitIndex != conn.ids.head.suitIndex && i.rank <= g.common.hypoStacks(i.suitIndex) + 1

				val finesseIds = // Option.when(idUncertain):
					if isBluff then currPlayableIds else
						// Allow connecting on self blind plays (allow hidden ones since they can actually allow more plays)
						state.hands(conn.reacting).foldLeft(state.playableSet): (acc, order) =>
							if !g.isBlindPlaying(order) then acc else
								acc.union(g.future(order).intersect(acc).flatMap(_.next))
						.difference(state.trashSet)

				val maybeFinessed =
					conn.matchesP:
						case _: FinesseConn =>
							// Finesse that could be ambiguous
							fps.length + ambiguousOwn.length > 1 &&
							!(fps ++ ambiguousOwn).forall: fp =>
								fp.connections.existsM:
									case f: FinesseConn => f.order == conn.order

						case _: PromptConn => g.me.thoughts(focus).possible.exists: i =>
							// Could be hidden? (TODO: Investigate why this is here.)
							i.suitIndex != conn.ids.head.suitIndex
					&& !(
						// All ids critical, can't be ambiguous? (TODO: Are these the same condition?)
						(conn.ids.forall(state.isCritical) && state.deck(focus).id().exists(fp.ids.contains)) ||
						// Colour finesses are guaranteed if the focus cannot be a finessed identity, unless it's a bluff or ambiguous with us
						(ambiguousOwn.isEmpty && clue.kind == ClueKind.Colour && conn.ids.forall(!g.me.thoughts(focus).possible.contains(_)) && !conn.matchesP { case f: FinesseConn => f.isBluff })
					)

				val baseFStatus =
					if !maybeFinessed then
						Nil
					else if receiver == state.ourPlayerIndex then
						List(FStatus.PossiblyOn(state.ourPlayerIndex))
					else
						List(
							Option.when(giver != state.ourPlayerIndex && conn.reacting != state.ourPlayerIndex)
								(FStatus.PossiblyAmbiguous(state.ourPlayerIndex)),
							Option.when(conn.reacting != receiver)
								(FStatus.PossiblyOn(receiver))
						).flatten

				val fStatus =
					if trashProofOrders.contains(conn.order) then
						baseFStatus :+ FStatus.ProvingTrashTo(receiver)
					else
						baseFStatus

				if fStatus.nonEmpty then
					Log.highlight(Console.GREEN, s"setting finesse status to $fStatus on ${conn.order}! ${finesseIds.fmt(state)}")

				g.copy(
					xmeta = g.xmeta.updated(conn.order, g.xmeta(conn.order).copy(
						idUncertain = idUncertain,
						fStatus = (g.xmeta(conn.order).fStatus ++ fStatus).distinct,
						finesseIds = Some(finesseIds))))
			.pipe: g =>
				conn match
					case f: FinesseConn =>
						val status =
							if f.possiblyBluff then
								if conn.reacting == state.ourPlayerIndex then
									CardStatus.FMaybeBluffed
								else
									CardStatus.MaybeBluffed
							else if f.bluff then
								CardStatus.Bluffed
							else
								CardStatus.Finessed

						g.withMeta(conn.order): m =>
							m.copy(status = status, hidden = f.hidden)
						.withXMeta(conn.order): x =>
							x.copy(turnFinessed = x.turnFinessed.orElse(Some(state.turnCount)))

					case c: PlayableConn if isUnknownPlayable && (fp.isBluff || state.deck(focus).id().isDefined || fps.count(!_.symmetric) == 1) =>
						val target = fp.connections.lift(connI + 1).map(_.order).getOrElse(focus)
						val existingLink = g.common.links.existsM:
							case Link.Promised(orders, id, target) =>
								id == c.id && orders == FastBitSet.from(c.linked)

						if existingLink then g else
							Log.info(s"adding promised link ${c.linked} ${conn.ids.map(state.logId).mkString(",")} $target")
							g.copy(
								common = g.common.copy(
									links = Link.Promised(FastBitSet.from(c.linked), c.id, target) +: g.common.links))
					case _ => g
			.pipe: g =>
				conn match
					case f: PlayableConn if f.insertingInto.isDefined && !retroactive =>
						if f.reacting == state.ourPlayerIndex then
							// Write the shifted connections when we insert into our own layered finesse
							f.insertingInto.get.foldLeft(g): (acc, order) =>
								if shifted.contains(order) then acc else
									val ignore = FastBitSet.from(state.ourHand.filter(_ > f.order))
									val finesse = g.findFinesse(f.reacting, connected = ignore).getOrElse(throw new Error(s"tried to insert into $order but they had no finesse position!"))
									Log.info(s"shifting finesse to $finesse for old ids [${game.common.strInfs(state, order)}]")

									shifted += order

									acc.withThought(finesse): t =>
										t.copy(inferred = t.inferred.intersect(game.common.thoughts(order).inferred))
									.withMeta(finesse)(_.copy(status = CardStatus.Finessed).reason(state.turnCount))
									.withXMeta(finesse):
										_.copy(
											idUncertain = true,
											fStatus = Nil,
											finesseIds = game.xmeta(order).finesseIds,
											turnFinessed = Some(state.turnCount)
										)
						else
							// Otherwise, the receiver now knows the layer exists, so it's not hidden anymore
							state.hands(conn.reacting).foldLeft(g): (acc, order) =>
								if acc.meta(order).hidden then
									Log.info(s"undoing hidden on $order")
									acc.withMeta(order)(_.copy(hidden = false))
								else
									acc
					case _ => g
			.withMeta(conn.order)(_.reason(state.turnCount))

			// TODO: Finesses while finessed?
			modified += conn.order
			newGame

def importantFinesse(state: State, action: ClueAction, fps: Seq[FocusPossibility]) =
	val ClueAction(giver, receiver, _, _) = action

	fps.exists: fp =>
		val conns = fp.connections

		@annotation.tailrec
		def loop(playerIndex: Int): Boolean =
			// Looped around
			if playerIndex == giver then
				false

			// Clue must be given before the first finessed player, otherwise position may change.
			else if conns.existsM { case f: FinesseConn => f.reacting == playerIndex } then
				true

			// Target can't clue themselves, unknown conns can't clue
			else if playerIndex == receiver || conns.exists(c => c.reacting == playerIndex && !c.isInstanceOf[KnownConn]) then
				loop(state.nextPlayerIndex(playerIndex))

			else
				false	// This player could give the finesse

		loop(state.nextPlayerIndex(giver))

def urgentSave(ctx: ClueContext): Boolean =
	val ClueContext(_, game, action, _) = ctx
	val state = game.state

	// Log.info(s"checking if ${state.names(action.giver)} performed an urgent save")

	val validSave =
		ctx.focusResult.chop ||
		interpretTcm(ctx, log = false).exists: orders =>
			orders.forall(state.deck(_).id().exists(state.isCritical))
		||
		interpret5cm(ctx, log = false).matchesP:
			case Result5cm.Cm(order) => state.deck(order).id().exists(state.isCritical)

	if !validSave then
		return false

	val earlyGameClue = game.withMove(ClueInterp.Save).earlyGameClue(action.receiver)

	if earlyGameClue.isDefined then
		// Log.info(s"${state.names(receiver)} could clue ${earlyGameClue.get.fmt(state)}, not urgent save")
		return false

	@annotation.tailrec
	def loop(hypoState: State, playerIndex: Int): Boolean =
		if playerIndex == action.receiver then
			return true

		def getFinessedOrder(includeHidden: Boolean) =
			state.hands(playerIndex).filter: o =>
				game.isBlindPlaying(o) &&
				(includeHidden || !game.meta(o).hidden) &&
				game.copy(state = hypoState).common.orderPlayable(game, o, excludeTrash = true)
			.minByOption(game.xmeta(_).turnFinessed.getOrElse(99))

		getFinessedOrder(includeHidden = false) match
			case None => false
			case Some(_) =>
				val order = getFinessedOrder(includeHidden = true).get
				game.common.thoughts(order).id(infer = true) match
					case None     => loop(hypoState, state.nextPlayerIndex(playerIndex))
					case Some(id) => loop(hypoState.withPlay(id), state.nextPlayerIndex(playerIndex))

	loop(game.state, state.nextPlayerIndex(action.giver))

def resolveClue(ctx: ClueContext, fps: Seq[FocusPossibility], symmetricInterp: SymmetricInterp, looksDirect: Boolean, thinksStall: FastBitSet, ambiguousOwn: Seq[FocusPossibility] = Nil) =
	val ClueContext(prev, game, action, _) = ctx
	val state = game.state
	val ClueAction(giver, receiver, _, clue) = action
	val FocusResult(focus, chop, positional) = ctx.focusResult

	val symmetricFps =
		if receiver == state.ourPlayerIndex || fps.exists(_.save) then
			Nil
		else
			Log.highlight(Console.YELLOW, "finding symmetric connections!")
			val symmetricFps =
				game.common.thoughts(focus).inferred.filter: inf =>
					!game.invalidFocus(giver, clue, inf, ctx.focusResult) &&
					!fps.exists(_.ids.contains(inf))
				.flatMap:
					connect(ctx, _, looksDirect, thinksStall = FastBitSet.empty, findOwn = Some(receiver))

			symmetricFps
			// occamsRazor(ctx, symmetricFps, receiver)

	val ambiguousFps = if !game.allowFindOwn || giver == state.ourPlayerIndex || fps.exists(_.save) then Nil else
		Log.highlight(Console.YELLOW, "finding ambiguous connections!")

		val ambiguousFps =
			val poss = game.me.thoughts(focus).id().toList
				.when(_.isEmpty)(_ => game.me.thoughts(focus).inferred.toList)

			val normalAmbiguous = poss.filter: inf =>
				!game.invalidFocus(giver, clue, inf, ctx.focusResult) &&
				!(fps ++ ambiguousOwn).exists: fp =>
					fp.ids.contains(inf) && {
						fp.connections.forall(_.matchesP:
							case c: KnownConn => !game.xmeta(c.order).fStatus.contains(FStatus.PossiblyOn(state.ourPlayerIndex))
							case _: PlayableConn => true
						) ||
						(fp.connections.nonEmpty && fp.connections.forall(_.reacting == state.ourPlayerIndex))
					}
			.flatMap:
				connect(ctx, _, looksDirect, thinksStall = FastBitSet.empty, preferOwn = true, assumeTruth = true)		// An ambiguous connection is always delayed (can't be a bluff)
			.filter: fp =>
				!(fps ++ ambiguousOwn).exists(_.connections == fp.connections)

			val trashAmbiguous =
				if fps.exists(fp => fp.connections.nonEmpty && fp.connections.forall(_.reacting == state.ourPlayerIndex)) then
					Nil
				else
					connectTrashFinesses(ctx, looksDirect, thinksStall = FastBitSet.empty, preferOwn = true).filter: fp =>
						!(fps ++ ambiguousOwn).exists(_.connections == fp.connections)

			normalAmbiguous ++ trashAmbiguous

		// occamsRazor(ctx, ambiguousFps, receiver)
		ambiguousFps

	val allFps = filterFps(ctx, fps ++ symmetricFps ++ ambiguousFps)
	val simplestFps =
		val simplest = occamsRazor(ctx, allFps, receiver)

		// Simplest connections are all symmetric, but we could play into something more complicated
		if giver != state.ourPlayerIndex && simplest.forall(_.symmetric) && fps.nonEmpty then
			(fps ++ simplest).distinct
		else
			simplest

	val fpsToWrite =
		if simplestFps.forall(fp => fp.symmetric || fp.ambiguous) then
			simplestFps.map(fp => if fp.ambiguous then fp.copy(ambiguous = false) else fp)
		else
			simplestFps.filter(!_.ambiguous)

	val ownSymmetricFps =
		if !game.allowFindOwn || giver == state.ourPlayerIndex || receiver == state.ourPlayerIndex || fps.exists(_.save) then
			Nil
		else
			val receiverMinSimplicity = simplestFps.map(fpSimplicity(state, _, receiver, -1)).minOption.getOrElse(Double.MaxValue)

			game.common.thoughts(focus).inferred.filter: inf =>
				!game.invalidFocus(giver, clue, inf, ctx.focusResult) &&
				game.players(receiver).thoughts(focus).possible.contains(inf) &&
				!state.deck(focus).matches(inf) &&
				!state.heldOrders.exists: o =>
					o != focus &&
					prev.state.deck(o).clued && (
						(game.players(giver).thoughts(o).matches(inf, infer = true) && game.players(receiver).thoughts(o).matches(inf, infer = true)) ||
						(state.ourHand.contains(o) && game.me.thoughts(o).matches(inf, infer = true))
					)
				&&
				!simplestFps.exists(fp => fp.ids.contains(inf) && fpSimplicity(state, fp, receiver, -1) == 0)
			.flatMap:
				connect(ctx, _, looksDirect, thinksStall = FastBitSet.empty, preferOwn = true, assumeTruth = true)
			.filter: fp =>
				fp.connections.exists(_.reacting == state.ourPlayerIndex) &&
				!allFps.exists(fp2 => fp2.ids == fp.ids && fp2.connections == fp.connections) &&
				fpSimplicity(state, fp, receiver, -1) <= receiverMinSimplicity &&
				filterDominated(ctx, fps :+ fp).contains(fp)

	val trueFp = simplestFps.find(fp => state.deck(focus).id().exists(fp.ids.contains))

	lazy val stompedWc = game.waiting.exists: wc =>
		(!game.inEndgame || wc.needsBlindPlay) &&
		!wc.symmetric && !wc.ambiguousSelf &&
		wc.connections.exists: conn =>
			conn.order == focus ||
			(conn.ids.length == 1 && state.deck(focus).matches(conn.ids.head))

	lazy val badSave = fps.forall: fp =>
		fp.save && state.deck(focus).id().exists: id =>
			val dupes = visibleFind(state, game.me, id, excludeOrder = focus)
			dupes.exists: d =>
				val holder = state.holderOf(d)
				holder != giver && !game.chop(holder).contains(d)

	lazy val delayedBluff = trueFp.flatMap: trueFp =>
		Option.when(trueFp.isBluff && trueFp.connections.head.reacting == receiver):
			val reacting = trueFp.connections.head.reacting

			(fps ++ symmetricFps).filter: fp =>
				// !simplestFps.contains(fp) &&
				fp.connections.headOption.exists: conn =>
					conn.reacting != reacting ||
					conn.isInstanceOf[KnownConn] ||
					conn.isInstanceOf[PlayableConn]
				&&
				fpSimplicity(state, fp, reacting, state.ourPlayerIndex) <= fpSimplicity(state, trueFp, reacting, state.ourPlayerIndex)

	lazy val badAsymmetry = symmetricInterp match
		case SymmetricInterp.NoInterp => false
		case SymmetricInterp.Stall(interp) =>
			trueFp.exists:
				// The true connection requires a finesse or prompt from someone who thinks it looks like a stall
				_.connections.collectFirst {
					case f: FinesseConn => f
					case p: PromptConn => p
				}.exists: c =>
					thinksStall.contains(c.reacting)

	val interp =
		if state.deck(focus).id().isDefined && trueFp.isEmpty then
			Log.error(s"resolving clue but focus ${state.logId(focus)} doesn't match simplest fps [${simplestFps.foldLeft(IdentitySet.empty)((a, fp) => a.union(fp.ids)).fmt(state)}]!")
			ClueInterp.Mistake

		else if simplestFps.forall(_.symmetric) then
			Log.error(s"resolving clue but all focus possibilities are symmetric!")
			ClueInterp.Mistake

		else if badSave then
			Log.error("appears to be save clue but copy visible and not on chop!")
			ClueInterp.Mistake

		else if stompedWc then
			Log.error("cluing a card part of a waiting connection!")
			ClueInterp.Mistake

		else if delayedBluff.exists(_.nonEmpty) then
			Log.error(s"invalid bluff, symmetrically needs to delay for potential ${delayedBluff.get.map(fp => state.logConns(fp.connections, fp.ids)).mkString(",")}")
			ClueInterp.Mistake

		else if badAsymmetry then
			Log.error(s"invalid clue, true fp requires someone who thinks the clue is a stall to react!")
			ClueInterp.Mistake

		else if trueFp.map(_.save).getOrElse(fps.exists(_.save)) then
			ClueInterp.Save

		else if fps.exists(_.save) then
			ClueInterp.PlayLooksSave

		else
			ClueInterp.Play

	val undoScream =
		interp == ClueInterp.Save &&
		receiver == state.nextPlayerIndex(giver) &&
		game.dcStatus == DcStatus.Scream &&
		state.numPlayers > 2

	val trashFps = simplestFps.filter(_.trashFinesse)
	val trashPush = interp == ClueInterp.Play && positional.contains(Positional.TrashPush)

	game.withThought(focus): t =>
		val trashIds = trashFps.foldLeft(IdentitySet.empty)((a, fp) => a.union(fp.ids))
		val simplestIds = simplestFps.foldLeft(IdentitySet.empty)((a, fp) => a.union(fp.ids))
		val newInferred = t.inferred.union(trashIds).intersect(simplestIds)
			// If a non-finesse connection exists, the focus can't be a copy of it
			.filter: i =>
				!fps.filterNot(_.symmetric).flatMap(_.connections).existsM:
					case c: KnownConn    => c.id == i
					case c: PlayableConn => c.id == i
					case c: PromptConn   => c.id == i
		Log.highlight(Console.CYAN, s"final infs [${newInferred.fmt(state)}] $focus")
		t.copy(inferred = newInferred, infoLock = newInferred.toOpt)

	.when(_ => trashFps.nonEmpty): g =>
		action.orders.foldLeft(g): (acc, o) =>
			if prev.state.deck(o).clued then acc else
				acc.withMeta(o)(_.copy(trash = true))
					.when(_ => o != focus):
						_.withThought(o)(t => t.copy(inferred = t.possible.intersect(state.trashSet)))
		.pipe: g2 =>
			val tcmOrders = interpretTcm(ctx, log = true, assume = true).getOrElse(Nil)
			tcmOrders.foldLeft(performCM(g2, tcmOrders))(_.withMeta(_)(_.reason(state.turnCount)))

	.when(_ => trashPush): g =>
		prev.chop(receiver).fold(g): chop =>
			g.withMeta(chop)(_.copy(trash = true))
				.withThought(chop)(t => t.copy(inferred = t.possible.intersect(state.trashSet)))
		.withMeta(focus)(_.copy(status = CardStatus.CalledToPlay).reason(state.turnCount))
			.withXMeta(focus)(x => x.copy(
				turnFinessed = x.turnFinessed.orElse(Some(state.turnCount))
			))

	.pipe:
		assignConns(_, action, fpsToWrite, focus, ambiguousOwn ++ ambiguousFps)

	.when(_ => action.clue.kind == ClueKind.Rank):		// with a colour clue, there shouldn't be ambiguity about ids (maybe in rainbow?)
		def nextReacting(fp: FocusPossibility, i: Int) =
			fp.connections.lift(i + 1).map(_.reacting).getOrElse(action.receiver)

		simplestFps.foldLeft(_): (a, fp) =>
			if fp.symmetric || fp.complicated then a else
				fp.connections.zipWithIndex.foldLeft(a):
					case (acc, (conn, i)) =>
						def writePlayLink(conn: PlayableConn) =
							val nextReact = nextReacting(fp, i)

							conn.linked.length >= 1 &&
							!simplestFps.exists: fp2 =>
								val matchingIndex = fp2.connections.indexWhere:
									case p: PlayableConn => p.order == conn.order
									case _ => false

								fp2 != fp && {
									(fp2.save && fp2.ids.exists(!state.isPlayable(_))) ||
									// If there exists a focus possibility sharing this playable whose next reacting player is different,
									// don't write a play link (otherwise, playing this card may trigger writing playable ids on the receiver too early).
									(matchingIndex != -1 && nextReacting(fp2, matchingIndex) != nextReact)
								}

						conn match
							case conn @ PlayableConn(_, order, id, linked, hidden, _) if writePlayLink(conn) =>
								val allLinked = simplestFps.foldLeft(linked): (acc, fp2) =>
									if fp2.symmetric || fp2.ambiguous || fp2 == fp then acc else
										fp2.connections.find(c => !c.isInstanceOf[FinesseConn] && !acc.contains(c.order) && c.ids.forall(_.rank == id.rank)) match
											case None => acc
											case Some(conn) => conn.order +: acc

								val playLinks = acc.common.playLinks
								val target = fp.connections.lift(i + 1).map(_.order).getOrElse(focus)
								val existingIndex = playLinks.indexWhere: l =>
									l.orders == allLinked && l.target == target

								if existingIndex == -1 then
									val link = PlayLink(allLinked, IdentitySet.single(id), target)
									Log.info(s"adding play link ($linked) $allLinked -> $target for fp ${state.logConns(fp.connections, fp.ids)}")
									acc.copy(common = acc.common.copy(playLinks = link +: playLinks))
								else
									val existing = playLinks(existingIndex)
									val newLink = existing.copy(prereqs = existing.prereqs.union(id))
									acc.copy(
										common = acc.common.copy(
											playLinks = playLinks.updated(existingIndex, newLink)
										)
									)
							case _ => acc
	.pipe: g =>
		def requiresWc(fp: FocusPossibility) =
			fp.connections.existsM:
				case c: KnownConn => game.isBlindPlaying(c.order) || positional.contains(Positional.TrashPush)
				case _: PlayableConn => true
				case _: PromptConn => true
				case _: FinesseConn => true
			&&
			(simplestFps.contains(fp) || !fp.isBluff)		// A bluff can't be an ambiguous connection

		val (ambiguousFps, unambiguousFps) = allFps.partition(_.ambiguous)

		val unambiguousWcs = unambiguousFps.collect:
			case fp if requiresWc(fp) => WaitingConnection(
				fp.connections,
				giver,
				receiver,
				state.turnCount,
				focus,
				fp.ids,
				symmetric = fp.symmetric,
				ambiguousSelf = !simplestFps.contains(fp) || fp.complicated,	// If it's too complicated, it could be an ambiguous connection
				trashFinesse = fp.trashFinesse,
				needsBlindPlay = fp.needsBlindPlay
			)

		val ambiguousWcs = (ambiguousOwn ++ ambiguousFps ++ ownSymmetricFps).collect:
			case fp if requiresWc(fp) && fp.connections.nonEmpty && !fp.isBluff => WaitingConnection(
				fp.connections,
				giver,
				receiver,
				state.turnCount,
				focus,
				fp.ids,
				symmetric = fp.symmetric,
				ambiguousSelf = true,
				trashFinesse = fp.trashFinesse,
				needsBlindPlay = fp.needsBlindPlay
			)

		g.copy(
			waiting = g.waiting ++ unambiguousWcs ++ ambiguousWcs,
			clued1sOnChop = if chop then g.clued1sOnChop.incl(focus) else g.clued1sOnChop
		)
		.withMove(interp)
	.when(_ => undoScream): g =>
		Log.highlight(Console.CYAN, "undoing sdcm due to immediate save clue!")

		// Must be leftmost chop moved
		state.hands(giver).find(game.meta(_).cm).fold(g): oldChop =>
			g.withMeta(oldChop)(_.copy(status = CardStatus.None))

	.when(_.level >= Level.IntermediateFinesses): g =>
		val important = importantFinesse(g.state, action, fps)
		if important then
			Log.highlight(Console.YELLOW, s"important action for ${g.state.names(giver)}!")

		g.copy(
			importantFinesse = g.importantFinesse.updated(giver, important),
			savedCtx = g.savedCtx.updated(giver, Some(ctx.copy(
				prev = prev.copy(savedCtx = Vector.fill(state.numPlayers)(None)),
				game = game.copy(savedCtx = Vector.fill(state.numPlayers)(None))
			)))
		)

	.when(_.level >= Level.Context): g =>
		ctx.focusResult.positional match
			case Some(Positional.Stale1(originalFocus)) =>
				val newInferred = g.common.thoughts(originalFocus).inferred.difference(state.playableSet)
				val trash = newInferred.difference(state.trashSet).isEmpty

				Log.info(s"stale 1 on $originalFocus")

				g.withThought(originalFocus)(_.copy(inferred = newInferred))
					.withMeta(originalFocus)(_.copy(trash = trash))
			case _ => g

	// Perform 1 round of elim
	.when(_.common.thoughts(focus).id(infer = true).exists(state.isCritical)): g =>
		val focusId = g.common.thoughts(focus).id(infer = true).get

		state.heldOrders.foldLeft(g): (acc, o) =>
			if o == focus then acc else
				acc.withThought(o): t =>
					t.copy(inferred = t.inferred.difference(focusId))

	.withMeta(focus)(_.copy(focused = true))
