package scala_bot.basics

import scala_bot.lib.{CertainMapEntry,FastBitSet}
import scala_bot.utils._
import scala_bot.logger.Log

class CardElimResult(
	var player: Player,
	var changed: Boolean = false,
	var removals: FastBitSet = FastBitSet.empty,
	var resets: FastBitSet = FastBitSet.empty,
	var recursiveIds: IdentitySet = IdentitySet.empty
):
	def merge(other: CardElimResult) =
		player = other.player
		changed = changed || other.changed
		removals = removals.union(other.removals)
		resets = resets.union(other.resets)
		recursiveIds = recursiveIds.union(other.recursiveIds)

case class ElimOutcome(resets: FastBitSet, player: Player)

case class InfEntry(inferred: IdentitySet, orders: FastBitSet):
	def fmt(state: State) = s"InfEntry(${inferred.fmt(state)}, ${orders.fmt})"

extension (p: Player)
	/**
	 * Eliminates the given identity from the player's inferences and possibilities.
	 *
	 * @param state				The state
	 * @param id				The identity to eliminate.
	 * @param excludeHolders 	Player indices to exclude from elimination.
	 * @param excludeOwn		Orders to exclude from elimination
	 */
	private def updateMap(state: State, id: Identity, excludeOrders: FastBitSet): CardElimResult =
		val containingOrders = p.possibleMap(id.toOrd).difference(excludeOrders)
		if containingOrders.isEmpty then
			return CardElimResult(p)

		var changed = false
		var recursiveIds = IdentitySet.empty
		var crossElimRemovals = FastBitSet.empty

		var thoughts = p.thoughts
		var dirty = p.dirty
		var resets = FastBitSet.empty

		containingOrders.foreach: order =>
			val thought = thoughts(order)
			val noElim =
				!thought.possible.contains(id) ||
				excludeOrders.contains(order) ||
				p.certainMap(id.toOrd).contains(order, state.holderOf(order))

			if !noElim then
				changed = true
				val newInferred = thought.inferred.difference(id)
				val newPossible = thought.possible.difference(id)
				val reset = newInferred.isEmpty && !thought.reset

				thoughts = thoughts.updated(order,
					if reset then
						thought.copy(possible = newPossible).resetInferences()
					else if thought.infoLock.isDefined then
						val newInfoLock =
							val ids = thought.infoLock.get.difference(id)
							if ids.isEmpty then IdentitySetOpt.empty else ids.toOpt

						thought.copy(
							inferred = newInferred,
							possible = newPossible,
							infoLock = newInfoLock
						)
					else
						thought.copy(
							inferred = newInferred,
							possible = newPossible
						)
				)

				dirty = dirty.incl(order)

				if reset then
					resets = resets.incl(order)

				// Card can be further eliminated
				if newPossible.length == 1 then
					val recursiveId = newPossible.head
					val ord = recursiveId.toOrd

					p.certainMap(ord) = p.certainMap(ord).update(order, unknownTo = -1)

					recursiveIds = recursiveIds.union(recursiveId)
					crossElimRemovals = crossElimRemovals.incl(order)

		// crossElimCandidates = crossElimCandidates.filterNot(crossElimRemovals.contains)
		val newPlayer = if !changed then p else p.copy(
			thoughts = thoughts,
			dirty = dirty
		)
		CardElimResult(newPlayer, changed, crossElimRemovals, resets, recursiveIds)

	/** The "typical" empathy operation. If there are enough known instances of an identity, it is removed from every card (including future cards). */
	private def basicElim(state: State, ids: IdentitySet): CardElimResult =
		val res = CardElimResult(p)
		var eliminated = IdentitySet.empty

		ids.foreachOrd: ord =>
			if p.possibleMap(ord).nonEmpty && res.player.certainMap(ord).size == state.cardCount(ord) then
				val id = Identity.fromOrd(ord)
				val innerResult = res.player.updateMap(state, id, FastBitSet.empty)

				res.merge(innerResult)
				eliminated = eliminated.union(id)

		if res.recursiveIds.nonEmpty then
			val innerResult = res.player.basicElim(state, res.recursiveIds)
			res.merge(innerResult)

		res.player = res.player.copy(allPossible = res.player.allPossible.difference(eliminated))
		res

	/** When all cards have been drawn, everyone knows what cards everyone has (but not their arrangement). */
	private def performEndgameElim(state: State): CardElimResult =
		var dirty = p.dirty
		var newPlayer = p
		var changed = false
		var resets = FastBitSet.empty

		loop(0, _ < state.hands.length, _ + 1): i =>
			val hand = state.hands(i)
			val heldIds = hand.flatMap(p.thoughts(_).id())

			// All ids in the hand must be known, otherwise this elim can't be done
			// basicElim will take care of our own hand
			if heldIds.length == hand.length then
				val idSet = IdentitySet.from(heldIds)

				loop(0, _ < hand.length, _ + 1): j =>
					val order = hand(j)
					val prevPoss = newPlayer.thoughts(order).possible
					val nextPoss = prevPoss.intersect(idSet)

					if prevPoss != nextPoss then
						var reset = false
						val nextInfs = newPlayer.thoughts(order).inferred.intersect(nextPoss)
							.when(_.isEmpty): _ =>
								reset = true
								resets = resets.incl(order)
								nextPoss

						newPlayer = newPlayer.withThought(order)(_.copy(inferred = nextInfs, possible = nextPoss, reset = reset))
						dirty = dirty.incl(order)
						changed = true

		if changed then CardElimResult(newPlayer, changed, resets) else CardElimResult(p)

	/**
	 * The "sudoku" emathy operation, involving 2 parts:
	 * Symmetric info - if Alice has [r5,g5] and Bob has [r5,g5], then everyone knows how r5 and g5 are distributed.
	 * Naked pairs - If Alice has 3 cards with [r4,g5], then everyone knows that both r4 and g5 cannot be elsewhere (will be eliminated in basic_elim).
	 */
	private def performCrossElim(state: State, entries: FastBitSet, ids: IdentitySet): CardElimResult =
		val groups = FastBitSet.filledArray(state.variant.suits.length * 5)
		var groupIds = IdentitySet.empty

		val res = CardElimResult(p)

		entries.foreach: o =>
			val id = state.deck(o).id()
			if id.isDefined then
				val ord = id.get.toOrd
				groups(ord) = groups(ord).incl(o)
				groupIds = groupIds.union(id.get)

		groupIds.foreachOrd: ord =>
			val group = groups(ord)
			val certains = res.player.certainMap(ord).toFastBitSet.difference(group).size

			if group.size == state.cardCount(ord) - certains then
				val excludeOrders = group.foldLeft(group)((a, o) => a.union(state.hands(state.holderOf(o))))
				val innerResult = res.player.updateMap(state, Identity.fromOrd(ord), excludeOrders)
				res.merge(innerResult)

		// Now elim all the cards outside of this entry
		for id <- ids do
			val innerResult = res.player.updateMap(state, id, entries)
			res.merge(innerResult)

		val innerResult = res.player.basicElim(state, ids)
		res.merge(innerResult)
		res

	private def crossElim(
		state: State,
		remaining: FastBitSet,
		contained: FastBitSet = FastBitSet.empty,
		holders: FastBitSet = FastBitSet.empty,
		accIds: IdentitySet = IdentitySet.empty,
		multiplicity: Int = 0,
		certains: FastBitSet = FastBitSet.empty
	): CardElimResult =
		val impossibleMultiplicity = multiplicity - certains.size > contained.size + remaining.size

		val res = CardElimResult(p)

		if impossibleMultiplicity then
			return res

		if contained.size > 1 && multiplicity - certains.size == contained.size then
			val innerResult = performCrossElim(state, contained, accIds)
			if innerResult.changed then
				return innerResult
			else
				res.merge(innerResult)

		if remaining.isEmpty then
			res
		else
			// Check all remaining subsets that contain the next item
			val order = remaining.head
			val newAccIds = accIds.union(res.player.thoughts(order).possible)
			val delta = res.player.thoughts(order).possible.difference(accIds)

			val nextContained = contained.incl(order)
			val nextCertains =
				val allCertains = if delta.isEmpty then
					certains
				else
					var mCertains = certains
					delta.foreachOrd: ord =>
						mCertains = mCertains.union(res.player.certainMap(ord).toFastBitSet)
					mCertains

				allCertains.difference(nextContained)

			val nextMultiplicity = multiplicity + state.multiplicity(delta)

			val nextHolders = holders.incl(state.holderOf(order))
			val innerResult = res.player.crossElim(state, remaining.excl(order), nextContained, nextHolders, newAccIds, nextMultiplicity, nextCertains)

			res.merge(innerResult)

			if !innerResult.changed then
				res.merge(res.player.crossElim(state, remaining.excl(order), contained, holders, accIds, nextMultiplicity, certains))
			res

	private def generateMaps(state: State): (Array[FastBitSet], Array[CertainMapEntry]) =
		val certainMap = CertainMapEntry.filledArray(state.allIds.length)
		val possibleMap = FastBitSet.filledArray(state.allIds.length)

		// Populate the possible and certain maps based on hands
		loop(0, _ < state.numPlayers, _ + 1): playerIndex =>
			loop(0, _ < state.hands(playerIndex).length, _ + 1): i =>
				val order = state.hands(playerIndex)(i)
				val thought = p.thoughts(order)

				thought.possible.foreachOrd: ord =>
					possibleMap(ord) = possibleMap(ord).incl(order)

				thought.id(symmetric = p.isCommon) match
					case Some(id) =>
						val ord = id.toOrd
						val unknownTo = if thought.id(symmetric = true).isEmpty then state.holderOf(order) else -1
						certainMap(ord) = certainMap(ord).update(order, unknownTo = unknownTo)
					case None => ()

		var usedOrders = state.heldOrders
		var nextFreeOrder = 0

		def getNextFreeOrder() =
			while usedOrders.contains(nextFreeOrder) do
				nextFreeOrder += 1

			usedOrders = usedOrders.incl(nextFreeOrder)
			nextFreeOrder

		// Add all the certain entries for played/discarded cards
		loop(0, _ < state.variant.suits.length, _ + 1): suitIndex =>
			loop(0, _ < state.discardStacks(suitIndex).length, _ + 1): rank =>
				val discarded = state.discardStacks(suitIndex)(rank)
				val ord = Identity.ord(suitIndex, rank + 1)

				loop(0, _ < discarded.length, _ + 1): i =>
					val order =
						val dc = discarded(i)

						if dc == -1 then
							getNextFreeOrder()
						else
							usedOrders = usedOrders.incl(dc)
							dc

					certainMap(ord) = certainMap(ord).update(order, unknownTo = -1)

			loop(1, _ <= state.playStacks(suitIndex), _ + 1): rank =>
				val ord = Identity.ord(suitIndex, rank)
				certainMap(ord) = certainMap(ord).update(getNextFreeOrder(), unknownTo = -1)

		(possibleMap, certainMap)

	def cardElim(state: State): ElimOutcome =
		if p.dirty.isEmpty then
			return ElimOutcome(FastBitSet.empty, p)

		var resets = FastBitSet.empty
		var newPlayer = p

		if state.cardsLeft == 0 then
			val res = p.performEndgameElim(state)

			resets = resets.union(res.resets)
			newPlayer = res.player

		val (possibleMap, certainMap) = newPlayer.generateMaps(state)
		newPlayer = newPlayer.copy(certainMap = certainMap, possibleMap = possibleMap)

		var crossElimCandidates = FastBitSet.empty

		val res = newPlayer.basicElim(state, state.allIds)
		newPlayer = res.player
		resets = resets.union(res.resets)

		loop(0, _ < state.numPlayers, _ + 1): playerIndex =>
			loop(0, _ < state.hands(playerIndex).length, _ + 1): i =>
				val order = state.hands(playerIndex)(i)
				val thought = newPlayer.thoughts(order)
				val possible = thought.possible

				val canCrossElim = possible.length > 1 &&
					possible.length <= 9 &&
					// possible.difference(state.trashSet).nonEmpty &&
					state.multiplicity(possible) <= 9

				if canCrossElim then
					crossElimCandidates = crossElimCandidates.incl(order)

		var candidates = crossElimCandidates.filter: order =>
			val thought = newPlayer.thoughts(order)
			val certains =
				var sum = 0
				thought.possible.foreachOrd: ord =>
					sum += certainMap(ord).size
				sum

			thought.possible.length - certains <= Math.min(9, crossElimCandidates.size) &&
			state.multiplicity(thought.possible) - certains <= Math.min(9, crossElimCandidates.size)

		var changed = true

		while candidates.size > 1 && changed do
			val res = newPlayer.crossElim(state, candidates)

			changed = res.changed
			candidates = candidates.difference(res.removals)
			resets = resets.union(res.resets)
			newPlayer = res.player

		ElimOutcome(resets, newPlayer)

	def goodTouchElim(game: Game, except: Option[Int] = None): ElimOutcome =
		val state = game.state

		def canElim(order: Int) =
			val thought = p.thoughts(order)

			!game.meta(order).trash &&
			// !thought.reset &&
			game.meta(order).status != CardStatus.CalledToDiscard &&
			!thought.id(symmetric = true).isDefined &&
			thought.inferred.intersect(state.trashSet).nonEmpty &&
			thought.possible.difference(state.trashSet).nonEmpty &&
			game.isTouched(order)

		var dirty = p.dirty
		var resets = FastBitSet.empty
		var newThoughts = p.thoughts

		loop(0, _ < state.numPlayers, _ + 1): i =>
			if !except.contains(i) then
				val hand = state.hands(i)
				hand.foreach: order =>
					if canElim(order) then
						val thought = newThoughts(order)
						val newInferred = thought.inferred.difference(state.trashSet)
						val reset = newInferred.isEmpty && !thought.reset

						dirty = dirty.incl(order)

						val newThought = if reset then
							thought.resetInferences()
						else
							thought.copy(inferred = newInferred)
						newThoughts = newThoughts.updated(order, newThought)

						if reset then
							resets = resets.incl(order)

		ElimOutcome(resets, p.copy(thoughts = newThoughts, dirty = dirty))

	def elimLink(game: Game, matches: FastBitSet, focus: Int, id: Identity): Player =
		Log.info(s"eliminating ${game.state.logId(id)} link from focus (${p.name})! ${matches.fmt} --> $focus")

		val newThoughts = matches.foldLeft(p.thoughts): (thoughts, order) =>
			val thought = thoughts(order)
			val newInferred = if order == focus then
				IdentitySet.single(id)
			else
				thought.inferred.difference(id)

			val newThought =
				if newInferred.isEmpty && !thought.reset then
					thought.resetInferences()
					// .when(_ => game.goodTouch): t =>
						// val infs = t.inferred.filter(i => !p.isTrash(game, i, order) && i != id)
						// t.copy(inferred = if infs.isEmpty then t.possible else infs)
				else
					thought.copy(inferred = newInferred)

			thoughts.updated(order, newThought)

		p.copy(thoughts = newThoughts, dirty = p.dirty.union(matches))

	def findLinks(game: Game) =
		val state = game.state

		def linkable(order: Int) =
			val thought = p.thoughts(order)

			thought.inferred.length <= 2 &&
			thought.inferred.difference(state.trashSet).nonEmpty &&
			thought.id(symmetric = true).isEmpty &&
			!p.links.exists(_.getOrders.contains(order))

		var newPlayer = p

		state.hands.foreach: hand =>
			val infMap = hand.foldLeft(List.empty[InfEntry]): (acc, o) =>
				if !linkable(o) then acc else
					val infs = newPlayer.thoughts(o).inferred
					val index = acc.indexWhere(_.inferred == infs)

					if index == -1 then
						InfEntry(infs, FastBitSet.single(o)) +: acc
					else
						acc.updated(index, InfEntry(infs, acc(index).orders.incl(o)))

			infMap.foreach: entry =>
				val InfEntry(inferred, orders) = entry
				if orders.size > 1 then
					val focused = orders.filter: o =>
						game.meta(o).focused ||
						game.meta(o).status == CardStatus.GentlemansDiscard ||
						game.meta(o).status == CardStatus.Finessed

					if focused.size == 1 && inferred.length == 1 then
						newPlayer = newPlayer.elimLink(game, orders, focused.head, inferred.head)

					else if orders.size >= inferred.length then
						// We have enough inferred cards to elim elsewhere
						Log.info(s"adding link ${orders.fmt} infs ${inferred.fmt(state)} (${p.name})")
						newPlayer = newPlayer.copy(links = Link.Unpromised(orders, inferred) +: newPlayer.links)

		newPlayer

	def refreshLinks(game: Game) =
		val state = game.state

		val initial = (p.copy(links = Nil), List.empty[Int])
		val (newPlayer, sarcastics) = p.links.foldRight(initial): (link, acc) =>
			val (player, sarcastics) = acc
			link match
				case Link.Promised(orders, id, target) =>
					val viableOrders = orders.filter(player.thoughts(_).possible.contains(id))

					val skip = orders.exists(player.thoughts(_).matches(id, symmetric = true)) ||	// At least 1 card matches, promise resolved
						!player.thoughts(target).possible.exists(_.suitIndex == id.suitIndex) ||
						viableOrders.isEmpty

					if skip then
						acc
					else if viableOrders.size == 1 then
						Log.info(s"resolving promised link for ${state.logId(id)} to $viableOrders (${p.name})")
						(player.withThought(viableOrders.head)(_.copy(inferred = IdentitySet.single(id))), sarcastics)
					else
						if viableOrders.size < orders.size then
							Log.info(s"updating promised link for ${state.logId(id)} to $viableOrders (${p.name})")
						(player.copy(links = Link.Promised(viableOrders, id, target) +: player.links), sarcastics)

				case Link.Sarcastic(orders, id) =>
					val viableOrders = orders.filter(player.thoughts(_).possible.contains(id))

					// At least 1 card matches, promise resolved
					if orders.exists(player.thoughts(_).matches(id)) then
						acc
					else if viableOrders.isEmpty then
						Log.warn(s"promised sarcastic ${state.logId(id)} not found among cards $orders, rewind?")
						acc
					else if viableOrders.size == 1 then
						val order = viableOrders.head
						Log.info(s"resolving sarcastic link for ${state.logId(id)} from ${orders.fmt} to $order (${p.name})")
						(player.withThought(order)(_.copy(inferred = IdentitySet.single(id))),
							order +: sarcastics)
					else
						if viableOrders.size < orders.size then
							Log.info(s"updating sarcastic link for ${state.logId(id)} to ${viableOrders.fmt} (${p.name})")
						(player.copy(links = Link.Sarcastic(viableOrders, id) +: player.links), sarcastics)

				case Link.Unpromised(orders, ids) =>
					val revealed = orders.filter: o =>
						val thought = player.thoughts(o)

						thought.id(symmetric = true).nonEmpty ||
						ids.exists(!thought.possible.contains(_)) ||
						!state.heldOrders.contains(o)		// An unknown card was played/discarded hypothetically; in hypo, we would know what it is

					val focused = orders.filter(game.meta(_).focused)

					if revealed.nonEmpty then
						acc
					else
						ids.find(i => orders.exists(!player.thoughts(_).inferred.contains(i))) match
							case Some(lostInf) =>
								Log.info(s"linked orders ${orders.fmt} lost inference ${state.logId(lostInf)}")
								(player, sarcastics)
							case None if focused.size == 1 && ids.length == 1 && player.thoughts(focused.head).inferred == ids =>
								Log.info(s"resolving unpromised link for ${state.logId(ids.head)} to ${focused.head} (${p.name})")
								(player.elimLink(game, orders, focused.head, ids.head), sarcastics)
							case None =>
								(player.copy(links = link +: player.links), sarcastics)
		(sarcastics, newPlayer.findLinks(game))

	def refreshPlayLinks(game: Game) =
		p.playLinks.foldRight(p.copy(playLinks = Nil)):
			case (PlayLink(orders, prereqs, target), acc) =>
				val remOrders = orders.filter(o => game.state.heldOrders.contains(o))
				if remOrders.isEmpty then
					Log.highlight(Console.CYAN, s"all orders in play link (${orders.mkString}) played, target ${target} must be playable now!")
					acc.withThought(target): t =>
						t.copy(inferred = t.inferred.intersect(game.state.playableSet))
				else
					acc.copy(playLinks = PlayLink(remOrders, prereqs, target) +: acc.playLinks)

	def refreshSaveLinks(game: Game): Player =
		val state = game.state
		if p.saveLinks.isEmpty then
			return p

		p.saveLinks.foldRight(p.copy(saveLinks = Nil)): (link, acc) =>
			val thought = acc.thoughts(link.focus)

			if !state.heldOrders.contains(link.focus) || !thought.inferred.contains(link.id) || thought.reset then
				acc
			else if !p.isCommon && p.playerIndex != state.holderOf(link.focus) then
				acc.copy(saveLinks = link +: acc.saveLinks)
			else if !link.isPossible(acc, state) then
				Log.info(s"save condition disproven for ${state.logId(link.id)} on ${link.focus} (${p.name})!")
				val newInferred = thought.inferred.difference(link.id)
				val newInfoLock = thought.infoLock.mapO(_.difference(link.id))

				acc.withThought(link.focus): t =>
					if newInferred.isEmpty && !t.reset then
						t.resetInferences()
					else
						t.copy(
							inferred = newInferred,
							infoLock = if newInfoLock.existsO(_.isEmpty) then IdentitySetOpt.empty else newInfoLock
						)
			else
				acc.copy(saveLinks = link +: acc.saveLinks)
