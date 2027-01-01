package scala_bot.reactor

import scala_bot.basics._
import scala_bot.utils._
import scala_bot.logger.Log

def calcSlot(focusSlot: Int, slot: Int) =
	val other = (focusSlot + 5 - slot) % 5
	if other == 0 then 5 else other

private def calcTargetSlot(prev: Reactor, game: Reactor, order: Int, wc: ReactorWC) =
	val ReactorWC(_, reacter, receiver, receiverHand, _, focusSlot, _, _) = wc
	val reactSlot = prev.state.hands(reacter).indexOf(order) + 1
	val targetSlot = calcSlot(focusSlot, reactSlot)

	receiverHand.lift(targetSlot - 1) match
		case None =>
			Log.warn(s"receiver no longer has slot $targetSlot!")
			None
		case Some(receiveOrder) =>
			if !game.state.hands(receiver).contains(receiveOrder) then
				Log.warn(s"receiver no longer has order $receiveOrder!")
				None
			else
				Some((reactSlot, targetSlot))

def elimDcDc(state: State, common: Player, meta: Vector[ConvData], reacter: Int, receiverHand: Vector[Int], focusSlot: Int, targetSlot: Int) =
	// Entire hand is unplayable
	val (newCommon, newMeta) = elimPlayPlay(state, common, meta, reacter, receiverHand, focusSlot, receiverHand.length + 1)

	receiverHand.zipWithIndex.take(targetSlot - 1).foldLeft((newCommon, newMeta)) { case ((c, m), (receiveOrder, i)) =>
		val status = m(receiveOrder).status
		lazy val reactSlot = calcSlot(focusSlot, i + 1)

		val skip = status == CardStatus.CalledToPlay ||
			status == CardStatus.CalledToDiscard ||
			status == CardStatus.DragToPlay ||
			(state.deck(receiverHand(targetSlot - 1)).clued && !state.deck(receiveOrder).clued)

		if skip then
			(c, m)
		else
			state.hands(reacter).lift(reactSlot - 1) match
				case None => (c, m)
				case Some(reactOrder) if newCommon.thoughts(reactOrder).possible.difference(state.criticalSet).isEmpty =>
					(c, m)
				case _ =>
					val newCommon = c.withThought(receiveOrder)(t => t.copy(
						inferred = t.inferred.difference(state.trashSet)
					))
					Log.info(s"eliminated trash from slot ${i + 1} $receiveOrder - ${newCommon.strInfs(state, receiveOrder)}")
					(newCommon, newMeta)
	}

def elimPlayDc(state: State, common: Player, meta: Vector[ConvData], reacter: Int, receiverHand: Vector[Int], focusSlot: Int, targetSlot: Int) =
	// Entire hand is unplayable
	val (newCommon, newMeta) = elimPlayPlay(state, common, meta, reacter, receiverHand, focusSlot, receiverHand.length + 1)

	receiverHand.zipWithIndex.take(targetSlot - 1).foldLeft((newCommon, newMeta)) { case ((c, m), (receiveOrder, i)) =>
		val status = m(receiveOrder).status
		lazy val reactSlot = calcSlot(focusSlot, i + 1)

		val skip = status == CardStatus.CalledToPlay ||
			status == CardStatus.CalledToDiscard ||
			status == CardStatus.DragToPlay ||
			(state.deck(receiverHand(targetSlot - 1)).clued && !state.deck(receiveOrder).clued)

		if skip then
			(c, m)
		else
			state.hands(reacter).lift(reactSlot - 1) match
				case Some(reactOrder) if m(reactOrder).status != CardStatus.CalledToPlay && newCommon.thoughts(reactOrder).possible.intersect(state.playableSet).nonEmpty =>
					val newCommon = c.withThought(receiveOrder)(t => t.copy(
						inferred = t.inferred.difference(state.trashSet)
					))
					Log.info(s"eliminated trash from slot ${i + 1} $receiveOrder - ${newCommon.strInfs(state, receiveOrder)}")
					(newCommon, newMeta)
				case _ => (c, m)
	}

val updateMeta = (meta: Vector[ConvData], common: Player, receiveOrder: Int) =>
	if common.thoughts(receiveOrder).inferred.isEmpty then
		meta.updated(receiveOrder, meta(receiveOrder).copy(trash = true))
	else
		meta

def elimDcPlay(state: State, common: Player, meta: Vector[ConvData], reacter: Int, receiverHand: Vector[Int], focusSlot: Int, targetSlot: Int) =
	receiverHand.zipWithIndex.take(targetSlot - 1).foldLeft((common, meta)) { case ((c, m), (receiveOrder, i)) =>
		val status = m(receiveOrder).status
		lazy val reactSlot = calcSlot(focusSlot, i + 1)

		if status == CardStatus.CalledToPlay || status == CardStatus.CalledToDiscard || status == CardStatus.DragToPlay then
			(c, m)
		else
			state.hands(reacter).lift(reactSlot - 1) match
				case Some(reactOrder) if !common.thoughts(reactOrder).possible.difference(state.criticalSet).isEmpty =>
					val newCommon = c.withThought(receiveOrder)(t => t.copy(
						inferred = t.inferred.difference(state.playableSet)
					))
					Log.info(s"eliminated playables from slot ${i + 1} $receiveOrder - ${newCommon.strInfs(state, receiveOrder)}")
					(newCommon, updateMeta(m, newCommon, receiveOrder))
				case _ => (c, m)
		}

def elimPlayPlay(state: State, common: Player, meta: Vector[ConvData], reacter: Int, receiverHand: Vector[Int], focusSlot: Int, targetSlot: Int) =
	receiverHand.zipWithIndex.take(targetSlot - 1).foldLeft((common, meta)) { case ((c, m), (receiveOrder, i)) =>
		val status = m(receiveOrder).status
		lazy val reactSlot = calcSlot(focusSlot, i + 1)

		if status == CardStatus.CalledToPlay || status == CardStatus.CalledToDiscard || status == CardStatus.DragToPlay then
			(c, m)
		else
			state.hands(reacter).lift(reactSlot - 1).fold((c, m)): reactOrder =>
				common.thoughts(reactOrder).possible.intersect(state.playableSet) match
					case IdentitySet() => (c, m)

					case IdentitySet(id) =>
						val newCommon = c.withThought(receiveOrder)(t => t.copy(
							inferred = t.inferred.filter(i => !state.isPlayable(i) || i == id)
						))
						Log.info(s"eliminated playables except ${state.logId(id)} from slot ${i + 1} $receiveOrder - ${newCommon.strInfs(state, receiveOrder)}")
						(newCommon, updateMeta(m, newCommon, receiveOrder))

					case IdentitySet(_ @ _*) =>
						val newCommon = c.withThought(receiveOrder)(t => t.copy(
							inferred = t.inferred.difference(state.playableSet)
						))
						Log.info(s"eliminated playables from slot ${i + 1} $receiveOrder - ${newCommon.strInfs(state, receiveOrder)}")
						(newCommon, updateMeta(meta, newCommon, receiveOrder))
	}

def targetIDiscard(prev: Reactor, game: Reactor, wc: ReactorWC, targetSlot: Int, trueDirection: Boolean) =
	val common = game.common
	val order = wc.receiverHand(targetSlot - 1)
	val meta = game.meta(order)

	val unconventionalIds = prev.state.criticalSet.filter(id => !(game.state.isInverted(id) && game.state.isPlayable(id)))
	val newInferred = common.thoughts(order).inferred.difference(unconventionalIds)

	val newCommon = common.withThought(order)(t => t.copy(
		oldInferred = t.inferred.toOpt,
		inferred = newInferred
	))

	Log.info(s"targeting discard on $order ${newCommon.strInfs(game.state, order)}")

	val newMeta = game.meta.updated(order, meta.copy(
		status = if trueDirection then CardStatus.CalledToDiscard else CardStatus.DragToPlay,
		by = Some(wc.giver),
		trash = newInferred.isEmpty
	).reason(game.state.turnCount)
	.signal(game.state.turnCount))

	(newCommon, newMeta)

def targetIPlay(@annotation.unused _prev: Reactor, game: Reactor, wc: ReactorWC, targetSlot: Int, trueDirection: Boolean) =
	val state = game.state
	val order = wc.receiverHand(targetSlot - 1)

	val obviousPlays = game.common.obviousPlayables(game, state.holderOf(order))

	val selfPlayables = obviousPlays.foldLeft(state.playableSet): (acc, o) =>
			acc.union(game.common.thoughts(o).inferred.flatMap(_.next))
		.difference:
			IdentitySet.from:
				obviousPlays.flatMap(game.common.thoughts(_).id(infer = true))

	val newInferred = game.common.thoughts(order).inferred.intersect(selfPlayables)
		.when(_.isEmpty)(_ => game.common.thoughts(order).possible.intersect(selfPlayables))

	val newCommon = game.common.withThought(order)(t => t.copy(
		oldInferred = t.inferred.toOpt,
		inferred = newInferred,
		infoLock = newInferred.toOpt
	))

	Log.info(s"targeting play on $order (${newInferred.fmt(state)})")

	val newMeta = game.meta.updated(order, game.meta(order).copy(
		status = if trueDirection then CardStatus.DragToPlay else CardStatus.CalledToDiscard,
		by = Some(wc.giver),
		focused = true
	).reason(state.turnCount)
	.signal(state.turnCount))

	(newCommon, newMeta)

def reactDiscard(prev: Reactor, game: Reactor, playerIndex: Int, order: Int, wc: ReactorWC) =
	val state = game.state
	val ReactorWC(_, reacter, receiver, receiverHand, clue, focusSlot, inverted, turn) = wc
	lazy val knownTrash = prev.common.thinksTrash(prev, reacter)

	if playerIndex != reacter then
		game.withMove(DiscardInterp.None)
	else if inverted then
		// We were waiting for a response inversion and they reacted unnaturally
		val unnatural = prev.common.obviousPlayables(game, reacter).nonEmpty || {
			if knownTrash.isEmpty then
				prev.chop(reacter).forall(_ != order)
			else
				!knownTrash.contains(order)
		}

		if unnatural then
			game.rewind(turn, InterpAction(ClueInterp.Reactive)) match
				case Right(newGame) => newGame
				case Left(err) =>
					Log.warn(s"failed to rewind a response inversion! $err")
					game.withMove(DiscardInterp.None)
		else
			game.withMove(DiscardInterp.None)
	else
		calcTargetSlot(prev, game, order, wc).fold(game): (reactSlot, targetSlot) =>
			val targetPlay = clue.kind == ClueKind.Colour ^ game.knownInverted(wc.receiverHand(targetSlot - 1))

			val (newCommon, newMeta) = {
				if targetPlay then
					targetIPlay(prev, game, wc, targetSlot, trueDirection = clue.kind == ClueKind.Colour)
				else
					targetIDiscard(prev, game, wc, targetSlot, trueDirection = clue.kind == ClueKind.Rank)
			}
			.pipe: (c, m) =>
				if clue.kind == ClueKind.Colour then
					elimDcPlay(prev.state, c, m, reacter, receiverHand, focusSlot, targetSlot)
				else
					elimDcDc(prev.state, c, m, reacter, receiverHand, focusSlot, targetSlot)

			val action = if clue.kind == ClueKind.Colour then "play" else "dc"
			Log.info(s"reactive dc+$action, reacter ${state.names(reacter)} (slot $reactSlot) receiver ${state.names(receiver)} (slot $targetSlot), focus slot $focusSlot (order ${state.hands(receiver)(targetSlot - 1)})")
			game.copy(common = newCommon, meta = newMeta)
		.withMove(DiscardInterp.None)

def reactPlay(prev: Reactor, game: Reactor, playerIndex: Int, order: Int, wc: ReactorWC) =
	val state = game.state
	val ReactorWC(_, reacter, receiver, receiverHand, clue, focusSlot, inverted, turn) = wc

	if playerIndex != reacter then
		game.withMove(PlayInterp.None)
	else if inverted then
		val knownPlayables = prev.common.obviousPlayables(prev, reacter)
		// This should only trigger in 8 clue/locked/endgame situations, since
		// it wouldn't be inverted or reacter would have obvious playables otherwise.
		// .when(_.isEmpty)(_ => prev.players(reacter).thinksPlayables(prev, reacter).toVector)

		if !knownPlayables.contains(order) then
			(game.rewind(turn, InterpAction(ClueInterp.Reactive)) match
				case Right(newGame) => newGame
				case Left(err) =>
					Log.warn(s"Failed to rewind a response inversion! $err")
					game.withMove(PlayInterp.None)
			).when(_ => playerIndex == state.ourPlayerIndex): g =>
				Log.warn("play caused a stable clue to be reinterpreted as reactive!")
				g.withMove(PlayInterp.Mistake, overwrite = true)
		else
			game.withMove(PlayInterp.None)
	else
		calcTargetSlot(prev, game, order, wc).fold(game): (reactSlot, targetSlot) =>
			val targetPlay = clue.kind == ClueKind.Rank ^ game.knownInverted(wc.receiverHand(targetSlot - 1))

			val (newCommon, newMeta) = {
				if targetPlay then
					targetIPlay(prev, game, wc, targetSlot, trueDirection = clue.kind == ClueKind.Rank)
				else
					targetIDiscard(prev, game, wc, targetSlot, trueDirection = clue.kind == ClueKind.Colour)
			}
			.pipe: (c, m) =>
				if clue.kind == ClueKind.Rank then
					elimPlayPlay(prev.state, c, m, reacter, receiverHand, focusSlot, targetSlot)
				else
					elimPlayDc(prev.state, c, m, reacter, receiverHand, focusSlot, targetSlot)

			val action = if clue.kind == ClueKind.Colour then "dc" else "play"
			Log.info(s"reactive play+$action, reacter ${state.names(reacter)} (slot $reactSlot) receiver ${state.names(receiver)} (slot $targetSlot), focus slot $focusSlot (order ${state.hands(receiver)(targetSlot - 1)})")
			game.copy(common = newCommon, meta = newMeta)
		.withMove(PlayInterp.None)
