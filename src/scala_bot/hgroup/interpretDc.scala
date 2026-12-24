package scala_bot.hgroup

import scala_bot.basics._
import scala_bot.lib.FastBitSet
import scala_bot.utils._
import scala_bot.logger.Log

case class DiscardContext(prev: HGroup, game: HGroup, action: DiscardAction)

def interpretTransfer(ctx: DiscardContext, holder: Int, dupe: Option[Int]): (DiscardResult, Boolean) =
	val DiscardContext(prev, game, action) = ctx
	val state = game.state
	val DiscardAction(playerIndex, order, _id, _) = action
	val id = _id.get

	/** Tries to find a third copy of a card. */
	def findThird: Option[(Int, Int)] =
		if holder == state.ourPlayerIndex then
			None
		else
			val other = for
				otherHolder <- ((holder + 1) until state.numPlayers).view
				otherDupe   <- state.hands(otherHolder).find(state.deck(_).matches(id))
			yield
				(otherHolder, otherDupe)

			other.headOption

	if playerIndex == holder then
		val result =
			if dupe.exists(game.players(holder).thoughts(_).matches(id, infer = true)) then
				Log.info("discarded dupe of own hand")
				(result = DiscardResult.None, dda = false)

			else if state.cardCount(id.toOrd) - state.baseCount(id.toOrd) > 1 then
				findThird match
					case Some((otherHolder, otherDupe)) =>
						interpretTransfer(ctx, otherHolder, Some(otherDupe))
					case None if holder != state.ourPlayerIndex =>
						interpretTransfer(ctx, state.ourPlayerIndex, None)
					case _ =>
						(result = DiscardResult.Mistake, dda = true)
			else
				Log.warn(s"discarded useful ${state.logId(id)} but dupe was in their own hand!")
				(result = DiscardResult.None, dda = false)
		return result

	val cluedTargets = state.hands(holder).filter(o => game.isTouched(o) && validTransfer(game, id)(o))
	val inverted = state.isInverted(id)

	if cluedTargets.isEmpty then
		if game.level < Level.SpecialDiscards then
			Log.info("looked like out-of-level gd/baton! ignoring")
			(result = DiscardResult.Mistake, dda = true)

		else if state.isPlayable(id) || (prev.common.hypoPlays.contains(order) && !game.common.thoughts(order).reset) || prev.common.orderPlayable(prev, order) then
			def findGD(hypoGame: HGroup, connected: FastBitSet): Option[List[Int]] =
				val hypoState = hypoGame.state

				/** Whether discarding this card (instead of playing it) is plausible: it is trash, or another copy is visible or inferred. */
				def possibleTrash(i: Identity, f: Int) =
					hypoState.isBasicTrash(i) ||
					visibleFind(hypoState, hypoGame.me, i, infer = true, excludeOrder = f).nonEmpty ||
					hypoState.ourHand.exists(hypoGame.me.thoughts(_).inferred.contains(i))

				(if inverted then hypoGame.chop(holder) else hypoGame.findGD(holder, connected)).flatMap: f =>
					val finesseId =
						val futureIds = if inverted then game.future(f) else game.future(f).intersect(hypoGame.state.playableSet.union(state.allIds.filter(state.isInverted)))

						if futureIds.length == 1 then
							Some(futureIds.head)
						else
							game.me.thoughts(f).id()

					finesseId match
						case None => Some(List(f))
						case Some(i) if i.matches(id) => Some(List(f))
						case Some(i) if (if inverted ^ state.isInverted(i) then possibleTrash(i, f) else hypoState.isPlayable(i)) =>
							val nextState =
								if inverted ^ state.isInverted(i) then
									hypoState.withDiscard(i, f).copy(hands = hypoState.hands.updated(holder, hypoState.hands(holder).filter(_ != f)))
								else
									hypoState.withPlay(i)

							findGD(hypoGame.copy(state = nextState), connected.incl(f)).map: rest =>
								f +: rest
						case _ => None

			findGD(game, FastBitSet.empty) match
				case None =>
					findThird match
						case Some((otherHolder, otherDupe)) =>
							interpretTransfer(ctx, otherHolder, Some(otherDupe))

						case None if state.baseCount(id.toOrd) + 1 == state.cardCount(id.toOrd) =>
							Log.warn(s"couldn't gd to ${state.names(holder)}")
							(result = DiscardResult.Mistake, dda = true)

						case None if holder != state.ourPlayerIndex =>
							interpretTransfer(ctx, state.ourPlayerIndex, None)

						case _ =>
							Log.warn(s"couldn't gd to ${state.names(holder)}")
							(result = DiscardResult.Mistake, dda = true)

				case Some(orders) =>
					Log.info(s"gd to ${state.names(holder)}'s $orders")
					(result = DiscardResult.GentlemansDiscard(orders, inverted), dda = false)

		else
			val baton = (if inverted then game.chop(holder) else game.findFinesse(holder, FastBitSet.empty)) match
				case None => None
				case Some(f) =>
					game.me.thoughts(f).id() match
						case None if game.common.thoughts(f).possible.contains(id) => Some(f)
						case Some(i) if i.matches(id) => Some(f)
						case _ => None

			baton match
				case None =>
					Log.warn(s"couldn't baton to ${state.names(holder)}")
					(result = DiscardResult.Mistake, dda = true)
				case Some(order) =>
					Log.info(s"baton to ${state.names(holder)}'s $order")
					(result = DiscardResult.Baton(order, inverted), dda = false)

	else if dupe.exists(!cluedTargets.contains(_)) then
		Log.warn(s"looks like sarcastic discard to $cluedTargets, but should be $dupe!")
		(result = DiscardResult.Mistake, dda = false)

	else
		Log.info(s"sarcastic to ${state.names(holder)}'s $cluedTargets")
		(result = DiscardResult.Sarcastic(cluedTargets), dda = false)

def checkUsefulDcH(ctx: DiscardContext): (DiscardResult, Boolean) =
	val DiscardContext(prev, game, action) = ctx
	val state = game.state
	val DiscardAction(playerIndex, order, id, _) = action

	Log.info("interpreting useful dc!")

	if prev.common.thinksLocked(prev, playerIndex) && !prev.state.canClue then
		Log.highlight(Console.CYAN, s"locked sacrifice!")
		return (result = DiscardResult.None, dda = false)		// no dda after sacrifice?

	val dupe = (0 until state.numPlayers).findSome: i =>
		state.hands(i).find(state.deck(_).matches(id.get)).map(i -> _)

	dupe match
		case Some((dupeHolder, dupeOrder)) =>
			interpretTransfer(ctx, dupeHolder, Some(dupeOrder))

		case None if playerIndex == state.ourPlayerIndex =>
			// We discarded a card that we don't see nor have the other copy of
			(result = DiscardResult.Mistake, dda = true)

		case None =>
			// Since we can't find it, we must be the target
			interpretTransfer(ctx, state.ourPlayerIndex, None)

def transferWCs(ctx: DiscardContext, result: DiscardResult): HGroup =
	val DiscardContext(prev, game, action) = ctx
	val state = game.state
	val DiscardAction(playerIndex, order, _id, failed) = action
	val id = _id.get

	result match
		case DiscardResult.Sarcastic(orders) if orders.length == 1 =>
			val sarcastic = orders.head
			game.copy(
				waiting = game.waiting.map: wc =>
					val connIndex = wc.connections.indexWhere(_.order == order)

					wc.when(_ => connIndex != -1): _ =>
						Log.info(s"rewriting wc ${state.logConns(wc.connections, wc.inferences)}")
						wc.withConnections(wc.connections.updated(connIndex, KnownConn(
							reacting = state.holderOf(sarcastic),
							order = sarcastic,
							id = id
						)))
			)
		case DiscardResult.Sarcastic(orders) =>
			game.copy(
				waiting = game.waiting.map: wc =>
					val connIndex = wc.connections.indexWhere(_.order == order)

					wc.when(_ => connIndex != -1): _ =>
						Log.info(s"rewriting wc ${state.logConns(wc.connections, wc.inferences)}")
						val order =
							if orders.exists(game.unknown1) then
								game.next1(orders).get
							else
								orders.head

						wc.withConnections(wc.connections.updated(connIndex, PlayableConn(
							reacting = state.holderOf(order),
							order = order,
							linked = orders,
							id = id
						)))
			)
		case DiscardResult.GentlemansDiscard(orders, _) =>
			game.copy(
				waiting = game.waiting.map: wc =>
					val connIndex = wc.connections.indexWhere(_.order == order)

					wc.when(_ => connIndex != -1): _ =>
						Log.info(s"rewriting wc ${state.logConns(wc.connections, wc.inferences)}")
						wc.withConnections(wc.connections.updated(connIndex, PlayableConn(
							reacting = state.holderOf(orders.head),
							order = orders.head,
							linked = orders,
							id = id
						)))
			)
		case _ =>
			game

def interpretUsefulDcH(ctx: DiscardContext): Option[HGroup] =
	val DiscardContext(prev, game, action) = ctx
	val state = game.state

	val DiscardAction(playerIndex, order, _id, failed) = action

	val valid = !failed &&
		_id.exists: id =>
			!state.isBasicTrash(id) &&
			!prev.meta(order).trash &&
			prev.isTouched(order) && {
				val dupe = (0 until state.numPlayers).find: i =>
					state.hands(i).exists: o =>
						game.common.thoughts(o).matches(id, infer = true) &&
						state.deck(o).matches(id, assume = true)

				// Discarding a dupe in the same hand doesn't count as a useful dc
				dupe.forall(_ != playerIndex)
			}

	Option.when(valid):
		val id = _id.get

		(checkUsefulDcH(ctx) match
			case (DiscardResult.None, _) =>
				game.withMove(DiscardInterp.None).copy(dda = None)

			case (DiscardResult.Mistake, dda) =>
				game.copy(
					waiting = game.waiting.filterNot: wc =>
						wc.connections.exists(_.order == order) ||
						wc.focus == order
				)
				.when(_ => dda):
					_.checkDDA(playerIndex, _id)
				.withMove(DiscardInterp.Mistake)

			case (DiscardResult.GentlemansDiscard(targets, inverted), _) =>
				targets.foldLeft((game, state)):
					case ((acc, hypoState), o) =>
						val hidden = o != targets.last
						val inferred = if hidden then hypoState.playableSet else IdentitySet.single(id)
						val newState = game.me.thoughts(o).id().fold(hypoState): i =>
							hypoState.withPlay(i)

						acc.copy(
							common = acc.common.withThought(o)(_.copy(inferred = inferred)),
							meta = acc.meta.updated(o, game.meta(o).copy(
								status = if inverted then CardStatus.GDInverted else CardStatus.GentlemansDiscard,
								hidden = hidden
							))
						) -> newState
				._1
				.pipe: g =>
					val newCtx = ctx.copy(game = g)
					transferWCs(newCtx, DiscardResult.GentlemansDiscard(targets, inverted))
				.withMove(DiscardInterp.GentlemansDiscard)
				.copy(dda = None)

			case (DiscardResult.Baton(order, inverted), _) =>
				game.withThought(order)(_.copy(inferred = IdentitySet.single(id)))
					.withMeta(order)(_.copy(status = if inverted then CardStatus.GDInverted else CardStatus.Sarcastic))
					.withMove(DiscardInterp.Sarcastic)
					.copy(dda = None)

			case (DiscardResult.Sarcastic(orders), _) =>
				lazy val newGame = interpretSdcm(ctx)

				// Prefer to interpret shout over sarcastic if dupe is fully known to match
				if orders.length == 1 && game.common.thoughts(orders(0)).matches(id) && newGame.isDefined then
					newGame.get
				else
					game.copy(
						common = if !orders.forall(state.deck(_).clued) then game.common else game.common.copy(
							links = Link.Sarcastic(FastBitSet.from(orders), id) +: game.common.links
						),
						dda = None
					)
					.withMove(DiscardInterp.Sarcastic)
					.pipe: g =>
						val newCtx = ctx.copy(game = g)
						transferWCs(newCtx, DiscardResult.Sarcastic(orders))
		).copy(dcStatus = DcStatus.None)

def valid1ClueScream(game: HGroup, bob: Int) =
	val bobChop = game.chop(bob)
	bobChop.exists: o =>
		val hypo = game.withMeta(o)(_.copy(status = CardStatus.ChopMoved))
		hypo.common.thinksLocked(hypo, bob)

enum SdcmInterp:
	case Scream, Shout, Generation, Tocm, Mistake

	def toDcStatus: DcStatus = this match
		case Scream     => DcStatus.Scream
		case Shout      => DcStatus.Shout
		case Generation => DcStatus.Generation
		case Tocm       => DcStatus.None
		case Mistake    => throw new Error("can't convert mistake to dc status!")

private def checkSdcm(prev: HGroup, game: Game, action: DiscardAction): Option[SdcmInterp] =
	val (common, state) = (prev.common, prev.state)
	val DiscardAction(playerIndex, order, _, _) = action
	val bob = state.nextPlayerIndex(playerIndex)
	val cathy = state.nextPlayerIndex(bob)

	val chop = prev.chop(playerIndex)

	val (scream, mistake) =
		val unusual = chop.contains(order) && {
			common.thinksPlayables(prev, playerIndex).nonEmpty ||
			common.thinksTrash(prev, playerIndex).exists(state.deck(_).clued)
		}

		val validScream =
			state.numPlayers == 2 ||		// allow high-clue screams in 2p
			state.clueTokens == 0 ||
			(state.clueTokens == 1 && valid1ClueScream(prev, bob))

		if !unusual then
			(false, false)
		else if validScream then
			(true, false)
		else
			(false, true)

	if mistake then
		return Some(SdcmInterp.Mistake)

	val shout =
		prev.isSaved(order) &&
		common.thinksPlayables(prev, playerIndex).exists(_ != order) &&
		prev.me.thinksPlayables(prev, playerIndex).exists(_ != order) &&
		game.me.thinksPlayables(game, playerIndex).nonEmpty 	// still needs to be playable

	val ocm = prev.level >= Level.TrashMoves &&
		common.thinksTrash(prev, playerIndex).indexOf(order) > 0 && (
			shout ||
			(state.deck(order).clued && common.thinksPlayables(prev, playerIndex).isEmpty)
		)

	if common.thinksLocked(prev, bob) && state.clueTokens == 0 && !ocm then
		return None

	Option.when(scream || shout || ocm):
		val result =
			if scream then SdcmInterp.Scream
			else if shout then SdcmInterp.Shout
			else SdcmInterp.Tocm

		if ocm || state.numPlayers == 2 then
			result
		// else if state.clueTokens == 0 && common.thinksLoaded(prev, bob) then
		// 	Log.warn(s"${state.names(playerIndex)} discarded with a playable/kt but next player was safe! (echo?)")
		// 	SdcmInterp.Generation
		else if cathy == state.ourPlayerIndex || common.thinksLoaded(prev, cathy) then
			result
		else
			val generation = state.clueTokens == 0 && prev.chop(cathy).exists: o =>
				state.deck(o).id().exists: id =>
					(state.isCritical(id) || state.isPlayable(id)) &&
					visibleFind(state, prev.players(playerIndex), id, infer = true, excludeOrder = o).isEmpty

			if generation then SdcmInterp.Generation else result

def interpretSdcm(ctx: DiscardContext): Option[HGroup] =
	val DiscardContext(prev, game, action) = ctx
	val state = game.state
	val DiscardAction(playerIndex, order, id, failed) = action

	if game.inEndgamePace || (state.remScore < state.variant.suits.length && prev.state.canClue) || failed || prev.meta(order).status == CardStatus.GDInverted then
		return None

	val bob = state.nextPlayerIndex(playerIndex)

	lazy val mistakeGame = game.copy(dcStatus = DcStatus.None)
		.checkDDA(playerIndex, id)
		.withMove(DiscardInterp.Mistake)

	checkSdcm(prev, game, action).flatMap: interp =>
		if interp == SdcmInterp.Mistake then
			Some(mistakeGame)
		else
			val index = prev.common.thinksTrash(prev, playerIndex).indexOf(order)
			val offset =
				if game.level >= Level.TrashMoves && (interp == SdcmInterp.Shout || interp == SdcmInterp.Tocm) && index != -1 then
					index + (if interp == SdcmInterp.Tocm then 0 else 1)
				else
					1
			val target = (playerIndex + offset) % state.numPlayers
			val targetChop = game.chop(target)

			if game.level < Level.LastResorts then
				// Only allow generation and screaming for criticals when out-of-level
				val mistake = interp.matchesP:
					case SdcmInterp.Scream => targetChop.flatMap(state.deck(_).id()).exists(!state.isCritical(_))
					case SdcmInterp.Shout  => true

				if mistake then
					Log.warn(s"interpreted out-of-level ${interp.toString().toLowerCase()} but not emergency!")
					Some(game.withMove(DiscardInterp.Mistake))
				else
					Log.warn(s"interpreted out-of-level ${interp.toString().toLowerCase()} in an emergency!")
					None

			else if target == playerIndex || (interp != SdcmInterp.Generation && targetChop.isEmpty) then
				Log.warn(s"interpreted ${interp.toString().toLowerCase()} but ${state.names(target)} has no chop! interpreting mistake")
				Some(mistakeGame)

			else if interp == SdcmInterp.Scream && game.common.thinksLoaded(prev, bob) then
				Log.warn(s"${state.names(playerIndex)} discarded with a playable/kt but next player was safe! (echo?) checking pos dc")

				interpretPosDc(ctx).orElse:
					Some(mistakeGame)

			else
				val targetChopId = targetChop.flatMap(state.deck(_).id())
				val mistake =
					((interp == SdcmInterp.Tocm || offset > 1) && game.common.thinksLoaded(prev, target)) ||
					targetChopId.exists: i =>
						(!state.isInverted(i) && state.hands(target).exists(o => targetChop.get != o && state.deck(o).matches(i))) ||		// duped in same hand
						(state.isInverted(i) && state.isPlayable(i)) || {				// playable orange
							!(state.isInverted(i) && !state.isPlayable(i)) &&			// allow screaming for unplayable orage
							(if interp == SdcmInterp.Scream || interp == SdcmInterp.Tocm || offset > 1 then
								prev.common.hypoStacks(i.suitIndex) + 1 != i.rank &&
								!state.isCritical(i)
							else if interp == SdcmInterp.Shout then
								state.isBasicTrash(i)
							else
								false)
						}

				if mistake then
					Log.warn(s"interpreted ${interp.toString().toLowerCase()} but ${state.names(target)}'s chop isn't worth saving!")
				else
					Log.info(s"interpreting ${interp.toString().toLowerCase()}!")

				Some:
					game.copy(dcStatus = interp.toDcStatus)
						.checkDDA(playerIndex, id)
						.withMove(if mistake then DiscardInterp.Mistake else DiscardInterp.Emergency)
						.when(_ => interp != SdcmInterp.Generation): h =>
							h.withMeta(targetChop.get)(_.copy(status = CardStatus.ChopMoved))

private def playablePoss(game: HGroup, playerIndex: Int, discarder: Int) =
	val state = game.state
	val player = game.players(playerIndex)

	// Disregard connecting plays on discarder or target (too slow)
	val slowPlays = player.hypoPlays.filter: o =>
		val holder = state.holderOf(o)
		holder == playerIndex || holder == discarder

	Log.info(s"slow plays ${slowPlays.fmt} ${player.hypoPlays.fmt} ${player.hypoStacks}")

	for
		(stack, suitIndex) <- player.hypoStacks.zipWithIndex
		id = Identity(suitIndex, stack + 1)
			if !player.isTrash(game, id, -1) && !slowPlays.exists: o =>
				state.deck(o).id().orElse(player.thoughts(o).id(infer = true)).exists(_.playedBefore(id))
	yield
		id

enum PosDcResult:
	case NotPosDc
	case Mistake
	case PosDc(targets: IndexedSeq[(Int, Vector[Identity])])

private def checkPosDc(ctx: DiscardContext): PosDcResult =
	val DiscardContext(prev, game, action) = ctx
	val DiscardAction(playerIndex, order, id, failed) = action
	val state = game.state
	val thought = prev.common.thoughts(order)
	val slot = prev.state.hands(playerIndex).indexOf(order) + 1

	val expectedDc = prev.common.thinksTrash(prev, playerIndex)
		.filter(state.deck(_).clued)
		.maxOption
		.orElse(prev.chop(playerIndex))

	// Locked hand, blind played a chop moved card that could be good, discarded expected card
	val unintended =
		(failed && prev.common.thinksPlayables(prev, playerIndex).contains(order)) ||
		prev.common.thinksPlayables(prev, playerIndex).isEmpty && expectedDc.forall: o =>
			if !failed then
				order == o
			else
				prev.meta(order).status == CardStatus.ChopMoved &&
				thought.possible.intersect(state.playableSet).nonEmpty

	if unintended then
		return PosDcResult.NotPosDc

	val numPlays = if (action.failed && !expectedDc.contains(order) && prev.state.clueTokens < 8) ^ id.exists(state.isInverted) then 2 else 1

	val targets = {
		for
			i <- 1 until state.numPlayers
			index = (playerIndex + i) % state.numPlayers if index != state.ourPlayerIndex && state.hands(index).length >= slot
			targetOrder = state.hands(index)(slot - 1) if !game.common.thinksPlayables(game, index).contains(targetOrder)
			poss = playablePoss(game, index, playerIndex) if poss.exists(state.deck(targetOrder).matches(_))
		yield
			// Find the latest player with an unknown playable
			(index, poss)
	}
	// If we haven't found a target, check if we can be the target.
	.when(_.length < numPlays && playerIndex != state.ourPlayerIndex): targets =>
		val poss = playablePoss(game, state.ourPlayerIndex, playerIndex)

		if state.ourHand.lift(slot - 1).exists(game.me.thoughts(_).inferred.intersect(poss).nonEmpty) then
			targets :+ (state.ourPlayerIndex, poss)
		else
			Log.info(s"can't use us ${state.ourHand.lift(slot - 1).map(game.me.strInfs(game.state, _))} ${poss.map(state.logId).mkString(",")}")
			targets

	if targets.length < numPlays then
		Log.warn(s"weird discard detected, but not enough pos dc targets! ${targets.map(t => state.names(t._1))}")
		PosDcResult.Mistake
	else
		// Only take the last N reacting players.
		PosDcResult.PosDc(targets.takeRight(numPlays))

def interpretPosDc(ctx: DiscardContext): Option[HGroup] =
	val DiscardContext(prev, game, action) = ctx
	val DiscardAction(playerIndex, order, _, failed) = action
	val state = game.state
	val slot = prev.state.hands(playerIndex).indexOf(order) + 1

	if game.level < Level.Endgame || !game.inEndgameState then
		return None

	checkPosDc(ctx) match
		case PosDcResult.NotPosDc => None
		case PosDcResult.Mistake => Some(game.withMove(DiscardInterp.Mistake))
		case PosDcResult.PosDc(targets) =>
			targets.foldRight((game, List.empty[Connection])):
				case ((reacting, poss), (g, conns)) =>
					val order = state.hands(reacting)(slot - 1)
					val newInferred = g.common.thoughts(order).inferred.intersect(poss)
					val newGame = g.withThought(order): t =>
						t.copy(
							oldInferred = t.inferred.toOpt,
							inferred = newInferred,
						)
					.withMeta(order):
						_.copy(status = CardStatus.CalledToPlay, focused = true)

					val conn = PositionalConn(
						reacting,
						order,
						newInferred.toList,
						ambiguousOwn =
							if targets.exists(_._1 == state.ourPlayerIndex) || playerIndex == state.ourPlayerIndex then None else
								state.ourHand.lift(slot - 1).map:
									_ -> playablePoss(g, state.ourPlayerIndex, playerIndex).toList
					)

					Log.info(s"interpreting pos on ${state.names(reacting)} slot $slot! ($order)")
					(newGame, conn +: conns)
			.pipe: (g, conns) =>
				val focus = conns.last.order
				Some:
					g.copy(
						waiting = PositionalWC(
							connections = conns,
							giver = playerIndex,
							receiver = targets.last._1,
							turn = state.turnCount,
							focus = focus,
							inference = state.deck(focus).id().getOrElse(Identity(0, 1))
						) +: g.waiting,
						dcStatus = DcStatus.None,
						dda = None
					)
					.withMove(DiscardInterp.Positional)
