package scala_bot.reactor

import scala_bot.basics._
import scala_bot.utils._
import scala_bot.logger.Log
import scala.util.boundary, boundary.break

enum StableResult:
	/** A valid stable clue. Includes the interpretation and the updated game. */
	case Stable(interp: ClueInterp, newGame: Reactor)
	/** The reacter knows that this stable clue doesn't work, and will try to react. */
	case TryReactive
	/** The reacter doesn't know that this stable clue doesn't work. */
	case Mistake

private def reactiveFocus(state: State, receiver: Int, action: ClueAction) =
	val ClueAction(_, _, orders, clue) = action
	lazy val (_, focusIndex) = state.hands(receiver).zipWithIndex
		.filter((o, _) => orders.contains(o))
		.maxBy((o, _) => if o == state.hands(receiver)(0) then -1 else o)

	clue.kind match
		case ClueKind.Colour =>
			if state.variant.rainbowish || state.variant.rankMods.exists(_.contains(VarMod.Rainbowish)) then clue.value + 1 else focusIndex + 1
		case ClueKind.Rank =>
			if state.variant.pinkish || state.variant.rankMods.exists(_.contains(VarMod.Pinkish)) then clue.value else focusIndex + 1

def interpretStable(prev: Reactor, game: Reactor, action: ClueAction, stall: Boolean) =
	val ClueAction(giver, receiver, _, _) = action

	val bob = game.state.nextPlayerIndex(giver)

	lazy val reactiveGame =
		val hypoGame = prev.withState(_.addAction(action))
		.onClue(action)
		.elim()

		interpretReactive(prev, hypoGame, action, bob, looksStable = true)

	tryStable(prev, game, action, stall) match
		case StableResult.TryReactive if receiver != bob =>
			reactiveGame

		case StableResult.Stable(interp, newGame) =>
			if receiver != bob && badStable(prev, newGame, action, interp, stall) then
				reactiveGame
			else
				(interp, newGame)

		case _ =>
			(ClueInterp.Mistake, game)

private def tryStable(prev: Reactor, game: Reactor, action: ClueAction, stall: Boolean): StableResult =
	Log.info(s"interpreting stable clue!")
	val state = game.state
	val ClueAction(giver, receiver, orders, clue) = action
	val newlyTouched = orders.filter(!prev.state.deck(_).clued)
	val nextPlayerIndex = state.nextPlayerIndex(giver)

	game.when(_ => clue.kind == ClueKind.Rank && newlyTouched.nonEmpty): g =>
		val trashPush = (0 until state.variant.suits.length).forall(suitIndex => state.isBasicTrash(Identity(suitIndex, clue.value)))
		lazy val playableRankFocus =
			if state.variant.pinkish then
				g.state.hands(receiver).filter(!prev.state.deck(_).clued).minOption.filter(orders.contains).getOrElse(newlyTouched.max)
			else
				newlyTouched.max

		lazy val playableRank = (0 until state.variant.suits.length).forall: suitIndex =>
			val id = Identity(suitIndex, clue.value)
			!game.common.thoughts(playableRankFocus).possible.contains(id) || state.isBasicTrash(id) || state.isPlayable(id)

		if trashPush then
			val focus = newlyTouched.max
			g.withThought(focus): t =>
				t.copy(inferred = t.inferred.intersect(state.trashSet))
			.withMeta(focus):
				_.copy(trash = true)

		else if playableRank then
			val unneccessaryFocus = g.common.thoughts(playableRankFocus).possible.forall: i =>
				state.isBasicTrash(i) || state.heldOrders.exists(g.common.thoughts(_).matches(i))

			if unneccessaryFocus then
				Log.info("unnecessary focus!")
				g
			else
				val newInferred = g.common.thoughts(playableRankFocus).inferred.filter(i => state.isPlayable(i) && i.rank == clue.value)
					.when(_.isEmpty)(_ => g.common.thoughts(playableRankFocus).possible.filter(i => state.isPlayable(i) && i.rank == clue.value))

				Log.info(s"playable rank clue on $playableRankFocus! (${newInferred.fmt(state)})")

				g.withThought(playableRankFocus)(t => t.copy(
					inferred = newInferred,
					infoLock = newInferred.toOpt
				))
				.withMeta(playableRankFocus):
					_.copy(focused = true, status = CardStatus.CalledToPlay, by = Some(giver))
		else
			g
	.copy(
		waiting = Option.when(game.waiting.isEmpty && nextPlayerIndex != receiver):
			val focusSlot = reactiveFocus(state, receiver, action)

			Log.info("writing potential response inversion!")

			ReactorWC(
				giver,
				reacter = nextPlayerIndex,
				receiver,
				receiverHand = state.hands(receiver),
				clue,
				focusSlot,
				inverted = true,
				turn = state.turnCount
			)
		)
	.pipe: g =>
		checkFix(prev, g, action) match
			case FixResult.Normal(cluedResets, duplicateReveals) =>
				Log.info(s"fix clue! $cluedResets $duplicateReveals")
				return StableResult.Stable(ClueInterp.Fix, g)
			case _ => ()

		val common = g.common
		val prevPlayables = prev.common.obviousPlayables(prev, receiver)
			.concat(connectableSimple(prev, prev.players(giver), nextPlayerIndex, receiver)).distinct
		val playables = common.obviousPlayables(g, receiver)
			.concat(connectableSimple(g.withMove(ClueInterp.Play), g.players(giver), nextPlayerIndex, receiver)).distinct

		Log.info(s"playables $playables, prev_playables $prevPlayables")

		lazy val revealed = playables.filter: o =>
			orders.contains(o) &&
			!prevPlayables.contains(o) &&
			(clue.kind == ClueKind.Rank || prev.state.deck(o).clued)

		// Try connecting with an unknown playable
		lazy val revealConnectable = if nextPlayerIndex == receiver then None else
			val prevPlays = prev.common.obviousPlayables(prev, nextPlayerIndex)
			val possibleConnections =
				for
					o      <- orders if prev.state.deck(o).clued
					thought = game.common.thoughts(o) if game.state.hasConsistentInfs(thought, game.me)
					id     <- thought.id() if state.playableAway(id) == 1
				yield
					id.prev.get

			prevPlays.findSome: o =>
				val connectId = possibleConnections.find: id =>
					common.thoughts(o).inferred.contains(id)

				connectId.map(o -> _)

		if newlyTouched.isEmpty then
			val safeActions = playables.concat(common.thinksTrash(g, receiver).filter(prev.state.deck(_).clued))
			val oldSafeActions = prevPlayables.concat(prev.common.thinksTrash(prev, receiver))

			lazy val connectable = connectableSimple(game.withMove(ClueInterp.Reveal), game.common, state.nextPlayerIndex(giver), receiver)
				.filterNot(oldSafeActions.contains)

			if safeActions.exists(!oldSafeActions.contains(_)) then
				Log.info(s"revealed a safe action! ${safeActions.find(!oldSafeActions.contains(_)).get}")
				StableResult.Stable(ClueInterp.Reveal, g)

			else if stall then
				Log.info("stalling with fill-in/hard burn!")
				StableResult.Stable(ClueInterp.Stall, g)

			else if connectable.nonEmpty then
				Log.info(s"connecting to revealed playables! $connectable")
				StableResult.Stable(ClueInterp.Reveal, g)

			else
				revealConnectable match
					case Some(order, id) =>
						Log.info(s"connecting through unknown playable (${state.logId(id)})!")

						if state.deck(order).matches(id, assume = true) then
							val connectedGame = g.withThought(order): t =>
								 t.copy(inferred = IdentitySet.single(id))
							StableResult.Stable(ClueInterp.Reveal, connectedGame)
						else
							StableResult.Mistake

					case None if orders.forall(game.common.thoughts(_).id().isDefined) =>
						// All fully known - must be reactive
						StableResult.TryReactive

					case None =>
						val focus =
							lazy val muddyCards =
								val rainbowRanks = state.variant.rankMods.zipWithIndex.collect:
									case (mods, i) if mods.contains(VarMod.Rainbowish) => i

								orders.filter(game.knownAs(_, MUDDY, rainbowRanks)).sortBy(o => -o)

							if state.variant.pinkish && clue.kind == ClueKind.Rank then
								// Pink positional
								state.hands(receiver).lift(clue.value - 1)
							else if (state.variant.rankMods.exists(_.contains(VarMod.Rainbowish)) || state.variant.muddy || (state.variant.rainbowish && state.variant.pinkish)) && clue.kind == ClueKind.Colour && muddyCards.nonEmpty then
								// Mud clue
								val coloursAvailable = state.variant.colourableSuits.length
								val focusIndex = (clue.value - coloursAvailable + 6*muddyCards.length) % muddyCards.length

								muddyCards.lift(focusIndex)
							else
								val possiblePlays = orders.filter(game.common.thoughts(_).inferred.intersect(state.playableSet).nonEmpty)

								if clue.kind == ClueKind.Rank || state.variant.colourableSuits(clue.value).pinkish then
									possiblePlays.maxOption
								else
									possiblePlays.minOption

						if focus.isEmpty || state.deck(focus.get).id().exists(!state.isPlayable(_)) then
							Log.warn("looked like fill-in/hard burn outside of a stalling situation!")
							StableResult.TryReactive
						else
							val newGame = g
								.withThought(focus.get): t =>
									t.copy(inferred = t.inferred.intersect(state.playableSet))
								.withMeta(focus.get): m =>
									m.copy(status = CardStatus.CalledToPlay, by = Some(giver))
							Log.info(s"tempo clue on ${focus.get}!")
							StableResult.Stable(ClueInterp.Play, newGame)

		else if revealed.nonEmpty then
			Log.info(s"revealed a safe action! $revealed $prevPlayables")
			StableResult.Stable(ClueInterp.Reveal, g)

		else if revealConnectable.isDefined then
			val (connOrder, connId) = revealConnectable.get
			Log.highlight(Console.CYAN, s"revealed a potential safe action! playing $connOrder urgently as ${state.logId(connId)} to connect")

			if state.deck(connOrder).matches(connId, assume = true) then
				val connectedGame = g
					.withThought(connOrder): t =>
						t.copy(
							inferred = IdentitySet.single(connId),
							oldInferred = t.inferred.toOpt
						)
					.withMeta(connOrder):
						_.copy(urgent = true, status = CardStatus.CalledToPlay, by = Some(giver))
				StableResult.Stable(ClueInterp.Reveal, connectedGame)
			else
				StableResult.Mistake

		else if clue.kind == ClueKind.Rank && common.thoughts(newlyTouched.max).possible.forall(i => i.rank != clue.value || state.isBasicTrash(i)) then
			// at least 1 useful unplayable brown and clue didn't touch chop
			val brownishTcm =
				state.variant.brownish &&
				clue.kind == ClueKind.Rank &&
				!prev.common.obviousLoaded(game, receiver) &&
				state.variant.suits.zipWithIndex.exists: (suit, suitIndex) =>
					suit.brownish && state.playStacks(suitIndex) + 1 < state.maxRanks(suitIndex) &&
					!newlyTouched.contains(state.hands(receiver)(0))

			if brownishTcm then
				Log.info("brown direct discard!")
				StableResult.Stable(ClueInterp.Reveal, g)
			else
				Log.info("trash push!")
				refPlay(prev, g, action)

		else if clue.kind == ClueKind.Colour then
			Log.info("colour clue!")
			refPlay(prev, g, action)

		else
			Log.info(s"rank clue!")
			refDiscard(prev, g, action, stall)

/**
* Returns the best alternative clue, if it exists, and whether it is a ref play.
*/
private def alternativeClue(prev: Reactor, giver: Int, receiver: Int) =
	if prev.noRecurse then (None, false) else
		val state = prev.state

		@annotation.tailrec
		def recur(clues: collection.View[Clue], foundClue: Option[Clue] = None, refPlay: Boolean = false): (Option[Clue], Boolean) =
			if clues.isEmpty then (foundClue, refPlay) else
				val clue = clues.head

				if foundClue.isDefined && clue.kind != ClueKind.Colour then
					recur(clues.tail, foundClue, refPlay)
				else
					val action = Action.fromClue(state, clue, giver)
					val hypo = prev.copy(noRecurse = true).simulate(action, log = Some(false))
					val (badTouch, _, _) = badTouchResult(prev, hypo, action)

					if badTouch.nonEmpty then
						recur(clues.tail, foundClue, refPlay)
					else
						hypo.lastMove.get match
							case ClueInterp.Play => (Some(clue), true)
							case ClueInterp.Reveal => recur(clues.tail, Some(clue), false)
							case ClueInterp.Discard =>
								val dcTarget = hypo.state.hands(receiver).find: o =>
									hypo.gainedStatus(prev, o, CardStatus.CalledToDiscard)

								// TODO?: The dc target doesn't always exist. Consider a ref dc onto a card that previously had ctd.
								if dcTarget.exists(dc => state.isBasicTrash(state.deck(dc).id().get)) then
									recur(clues.tail, Some(clue), false)
								else
									recur(clues.tail, foundClue, false)
							case _ =>
								recur(clues.tail, foundClue, false)

		recur(state.allValidClues(receiver))

def badStable(prev: Reactor, game: Reactor, action: ClueAction, interp: ClueInterp, stall: Boolean = false): Boolean =
	val state = game.state
	val ClueAction(giver, receiver, _, clue) = action

	if interp == ClueInterp.Mistake then
		return true

	lazy val badPlayable = state.heldOrders.find: o =>
		!state.hasConsistentInfs(game.common.thoughts(o), game.me) && {
			(game.gainedStatus(prev, o, CardStatus.CalledToPlay) && prev.meta(o).status != CardStatus.DragToPlay) ||
			(game.gainedStatus(prev, o, CardStatus.DragToPlay) && !state.isInverted(o)) ||
			(game.gainedStatus(prev, o, CardStatus.CalledToDiscard) && state.isInverted(o))
		}

	lazy val dcTarget = state.hands(receiver).find: o =>
		game.gainedStatus(prev, o, CardStatus.CalledToDiscard) ||
		(game.gainedStatus(prev, o, CardStatus.DragToPlay) && game.state.isInverted(o))

	if receiver == state.ourPlayerIndex then
		false
	else if badPlayable.isDefined then
		val bad = badPlayable.get
		Log.warn(s"bad playable on $bad ${state.logId(bad)}!")
		true
	else if dcTarget.exists(o => state.isCritical(state.deck(o).id().get)) then
		Log.warn(s"critical discard on ${dcTarget.get}!")
		true
	else if game.noRecurse then
		false
	else
		val (altClue, refPlay) = alternativeClue(prev, giver, receiver)

		if stall && dcTarget.exists(o => state.isUseful(state.deck(o).id().get)) && altClue.isDefined then
			Log.warn(s"bad discard on ${dcTarget.get}! alt clue ${altClue.get.fmt(state)} was available!")
			true
		else if prev.state.turnCount == 1 && prev.state.clueTokens == 8 && clue.kind == ClueKind.Rank && refPlay then
			Log.warn(s"bad turn 1 rank clue! ${altClue.get.fmt(state)} is possible")
			true
		// Check for bad lock
		else if interp == ClueInterp.Lock && altClue.isDefined then
			Log.warn(s"alternative clue ${altClue.get.fmt(state)} was available!")
			true
		else if !stall then
			false
		else if interp == ClueInterp.Stall && altClue.isDefined then
			Log.warn(s"alternative clue ${altClue.get.fmt(state)} was available!")
			true
		else
			false

def interpretReactive(prev: Reactor, game: Reactor, action: ClueAction, reacter: Int, looksStable: Boolean): (ClueInterp, Reactor) =
	val state = game.state
	val ClueAction(giver, receiver, _, clue) = action

	Log.info("interpreting reactive clue!")
	Log.info(s"reacter: ${state.hands(reacter)} (${state.names(reacter)}), receiver: ${state.hands(receiver)} (${state.names(receiver)})")

	val focusSlot = reactiveFocus(state, receiver, action)

	val newGame = game.copy(
		waiting = Some(ReactorWC(
			giver,
			reacter,
			receiver,
			receiverHand = state.hands(receiver),
			clue,
			focusSlot,
			inverted = false,
			turn = state.turnCount
		))
	)

	if receiver == state.ourPlayerIndex then
		(ClueInterp.Reactive, newGame)
	else
		clue.kind match
			case ClueKind.Colour => interpretReactiveColour(prev, newGame, action, focusSlot, reacter, looksStable)
			case ClueKind.Rank   => interpretReactiveRank(prev, newGame, action, focusSlot, reacter)

def delayedPlays(game: Reactor, giver: Int, receiver: Int, stable: Boolean) =
	val (common, state, meta) = (game.common, game.state, game.meta)

	playersUntil(state.numPlayers, state.nextPlayerIndex(giver), receiver).foldLeft(List.empty[(Int, Identity)]): (acc, playerIndex) =>
		val playables = state.hands(playerIndex).find(meta(_).urgent) match
			case Some(urgent) =>
				// If they have an urgent discard, they can't play a connecting card.
				if meta(urgent).status == CardStatus.CalledToDiscard then
					Nil
				// If they have an urgent playable, they can only play that card.
				else
					List(urgent)
			case _ =>
				val obvious = common.obviousPlayables(game, playerIndex)
				// If they have more than 1 playable in a reverse reactive clue, they won't know which to play.
				// TODO: If the reacter has only one 1-away, they do know.
				if !stable && obvious.length > 1 then Nil else obvious

		playables.foldLeft(acc): (acc, o) =>
			// Only consider playing the leftmost of similarly-possible cards
			if playables.exists(p => p > o && common.thoughts(p).possible == common.thoughts(o).possible) then
				acc
			else
				common.thoughts(o).id(infer = true) match
					case Some(id) => (o, Identity(id.suitIndex, id.rank + 1)) +: acc
					case None => common.thoughts(o).inferred.difference(state.trashSet).map(i => o -> Identity(i.suitIndex, i.rank + 1)) ++: acc

def refPlay(prev: Reactor, game: Reactor, action: ClueAction): StableResult =
	val (common, state) = (game.common, game.state)
	val hand = state.hands(action.receiver)
	val newlyTouched = action.orders.filter(!prev.state.deck(_).clued)
	val target = newlyTouched.map(common.refer(prev, hand, _, left = true)).max

	lazy val brokePinkPromise = state.variant.pinkish &&
		state.deck(target).clued &&
		common.thoughts(target).possible.forall(i => i.rank != action.clue.value || state.isBasicTrash(i)) &&
		state.deck(target).id().exists(_.rank != action.clue.value)

	if game.isBlindPlaying(target) then
		Log.warn("targeting an already known playable!")
		StableResult.TryReactive
	else if game.meta(target).status == CardStatus.CalledToDiscard then
		Log.warn("targeting a card called to discard!")
		StableResult.TryReactive
	else if state.deck(target).clued && common.thinksInverted(state, target) then
		Log.warn(s"orange colour clue focusing chop!")

		val newGame =
			game.withThought(target): t =>
				t.copy(inferred = t.possible.intersect(state.trashSet), reset = true)
			.withMeta(target)(_.copy(status = CardStatus.DragToPlay, trash = true))
		Log.info(s"setting $target to ${newGame.common.strInfs(game.state, target)}")
		StableResult.Stable(ClueInterp.Reveal, newGame)
	else if brokePinkPromise then
		Log.warn("trash push targeting and touching slot 1 without pink promise!")
		StableResult.TryReactive
	else
		targetPlay(game, action, target, urgent = false, stable = true)

def targetPlay(game: Reactor, action: ClueAction, target: Int, urgent: Boolean, stable: Boolean): StableResult =
	val state = game.state
	val holder = state.holderOf(target)
	val possibleConns = delayedPlays(game, action.giver, holder, stable)

	val newInferred = game.common.thoughts(target).inferred.filter(i => state.isPlayable(i) || possibleConns.exists(_._2 == i))
		.when(_.isEmpty)(_ => game.common.thoughts(target).possible.filter(i => state.isPlayable(i) || possibleConns.exists(_._2 == i)))

	state.deck(target).id().fold(game): id =>
		possibleConns.find(_._2 == id).fold(game): (connOrder, _) =>
			Log.info(s"updating connecting $connOrder as ${state.logId(id.prev.get)} to be urgent")

			game.withThought(connOrder): t =>
				t.copy(
					oldInferred = t.inferred.toOpt,
					inferred = IdentitySet.single(id.prev.get)
				)
			.withMeta(connOrder):
				_.copy(
					urgent = true,
					status = CardStatus.CalledToPlay,
					by = Some(action.giver))
				.reason(state.turnCount)
	.withThought(target): t =>
		t.copy(
			oldInferred = t.inferred.toOpt,
			inferred = newInferred,
			infoLock = newInferred.toOpt
		)
	.withMeta(target):
		_.reason(state.turnCount).signal(state.turnCount)
	.pipe: g =>
		if (newInferred.isEmpty || !state.hasConsistentInfs(g.common.thoughts(target), g.me)) && !state.deck(target).id().exists(state.isInverted) then
			Log.warn(s"target $target was reset!")

			val newGame = g.withThought(target)(_.resetInferences())
			if action.receiver == state.nextPlayerIndex(action.giver) then
				if newGame.common.orderKt(newGame, target) then
					StableResult.Stable(ClueInterp.Stall, newGame)
				else
					StableResult.Mistake
			else
				StableResult.TryReactive
		else
			val invertedTarget =
				state.deck(target).id().exists(state.isInverted) ||
				(newInferred.nonEmpty && newInferred.forall(state.isInverted))

			val newGame = g.withMeta(target):
				_.copy(
					status = CardStatus.DragToPlay,
					by = Some(action.giver),
					focused = !invertedTarget,
					urgent = urgent
				)

			Log.info(s"targeting play $target (${state.names(holder)}), infs ${newGame.common.strInfs(state, target)}${if urgent then ", urgent" else ""}")
			StableResult.Stable(if invertedTarget then ClueInterp.Discard else ClueInterp.Play, newGame)

def targetDiscard(game: Reactor, action: ClueAction, target: Int, urgent: Boolean = false): StableResult =
	val meta = game.meta(target)
	val state = game.state

	val newGame = game.copy(
		common = game.common.withThought(target)(t => t.copy(
			inferred = t.inferred.difference(state.criticalSet.filter(id => !(state.isInverted(id) && state.isPlayable(id)))),
			oldInferred = t.inferred.toOpt
		)),
		meta = game.meta.updated(target, meta.copy(
			status = CardStatus.CalledToDiscard,
			by = Some(action.giver),
			urgent = urgent
		)
		.reason(state.turnCount)
		.signal(state.turnCount))
	)

	if newGame.common.thoughts(target).inferred.isEmpty then
		Log.warn(s"target $target was reset!")
		StableResult.TryReactive
	else
		Log.info(s"targeting discard $target (${state.names(state.holderOf(target))}), infs ${game.common.strInfs(state, target)}${if urgent then ", urgent" else ""}")
		StableResult.Stable(ClueInterp.Discard, newGame)

def refDiscard(prev: Reactor, game: Reactor, action: ClueAction, stall: Boolean): StableResult =
	boundary:
		val state = game.state
		val ClueAction(giver, receiver, orders, clue) = action
		val hand = state.hands(receiver)
		val newlyTouched = orders.filter(!prev.state.deck(_).clued)

		hand.filter(!prev.state.deck(_).clued).minOption match
			case Some(lockOrder) if orders.contains(lockOrder) =>
				if stall && state.nextPlayerIndex(receiver) == giver then
					Log.info("stall to Cathy's lock card!")
					StableResult.Stable(ClueInterp.Stall, game)

				else if prev.common.thinksLocked(prev, receiver) then
					Log.info("player was already locked!")
					StableResult.TryReactive

				else
					Log.info("locked!")

					game.when(_.state.variant.pinkish):
						_.withThought(lockOrder): t =>
							t.copy(inferred = t.inferred.filter(_.rank == clue.value))
						.withMeta(lockOrder):
							_.copy(focused = true)
						// Breaks pink promise
						.when(_.state.deck(lockOrder).id().exists(_.rank != clue.value)):
							break(if state.nextPlayerIndex(giver) == receiver then StableResult.Mistake else StableResult.TryReactive)
					.pipe: g =>
						val newGame = hand.foldLeft(g): (acc, order) =>
							acc.withMeta(order):
								_.copy(status = CardStatus.ChopMoved, by = Some(giver)).reason(state.turnCount)

						StableResult.Stable(ClueInterp.Lock, newGame)

			case _ =>
				val focus = newlyTouched.max
				val focusPos = hand.indexOf(focus)
				val targetIndex = hand.zipWithIndex.indexWhere((o, i) => i > focusPos && !state.deck(o).clued)

				Log.info(s"ref discard on ${state.names(receiver)}'s slot ${targetIndex + 1}")

				game.cond(_.state.variant.pinkish) {
					val promisedOrder = orders.filter(_ > hand(targetIndex)).min
					// Breaks pink promise when it could've been followed
					val brokePinkPromise = state.deck(promisedOrder).id().exists: id =>
						id.rank != clue.value && {
							val touch = state.clueTouched(hand, BaseClue(ClueKind.Rank, id.rank))
							val focus2 = touch.maxIf(!prev.state.deck(_).clued, 0)
							val targetIndex2 = hand.zipWithIndex.indexWhere((o, i) => i > hand.indexOf(focus2) && !state.deck(o).clued)

							targetIndex2 == targetIndex
						}

					_.withMeta(promisedOrder):
						_.copy(focused = true)
					.when(_ => brokePinkPromise):
						break(if state.nextPlayerIndex(giver) == receiver then StableResult.Mistake else StableResult.TryReactive)
				} {
					_.withMeta(focus)(_.copy(focused = true))
				}
				.pipe: g =>
					val newGame = g.withMeta(hand(targetIndex)):
						_.copy(
							status = CardStatus.CalledToDiscard,
							by = Some(giver))
						.reason(state.turnCount)
						.signal(state.turnCount)

					StableResult.Stable(ClueInterp.Discard, newGame)

def unacceptableClue(prev: Reactor, game: Reactor, action: ClueAction): Boolean =
	val (common, state) = (game.common, game.state)
	val ClueAction(giver, receiver, orders, clue) = action

	val (newTouched, _, _) = elimResult(prev, game, game.state.hands(receiver), orders)
	val (badTouch, trash, _) = badTouchResult(prev, game, action)
	val (_, playables) = playablesResult(prev, game)

	val newPlayables = state.heldOrders.filter: o =>
		game.gainedStatus(prev, o, CardStatus.CalledToPlay) ||
		(game.gainedStatus(prev, o, CardStatus.DragToPlay) && !state.isInverted(o)) ||
		(game.gainedStatus(prev, o, CardStatus.CalledToDiscard) && state.isInverted(o))

	val badPlayable = newPlayables.find(o =>
		!(game.me.hypoPlays.contains(o) || (prev.inEndgamePace && state.deck(o).id().exists(state.isPlayable))))

	if badPlayable.isDefined then
		val badPlay = badPlayable.get
		Log.warn(s"clue ${clue.fmt(state, receiver)} results in ${state.logId(badPlay)} ${badPlay} looking playable! ${game.me.hypoPlays.fmt}")
		return true

	game.lastMove match
		case Some(ClueInterp.Play) if playables.isEmpty && !prev.inEndgamePace =>
			Log.warn(s"clue ${clue.fmt(state, receiver)} looks like ref play but gets no playables!")
			true
		case Some(ClueInterp.Reveal) if playables.isEmpty && trash.nonEmpty && trash.forall(state.deck(_).clued) =>
			Log.warn(s"clue ${clue.fmt(state, receiver)} only reveals new trash but isn't a trash push!")
			true
		case Some(i) if i != ClueInterp.Reactive && badTouch.nonEmpty && newTouched.forall(badTouch.contains) && playables.isEmpty =>
			Log.warn(s"clue ${clue.fmt(state, receiver)} only bad touches and gets no playables! ${common.hypoPlays.fmt}")
			true
		case _ => false
