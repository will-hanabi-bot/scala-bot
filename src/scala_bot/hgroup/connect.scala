package scala_bot.hgroup

import scala_bot.basics._
import scala_bot.lib.FastBitSet
import scala_bot.utils._

import scala_bot.logger.{Log, Logger, LogLevel}

case class ConnectContext(
	looksDirect: Boolean,
	thinksStall: FastBitSet,
	connected: FastBitSet,
	ignore: FastBitSet = FastBitSet.empty
)

case class ConnectOpts(
	knownOnly: FastBitSet = FastBitSet.empty,
	assumeTruth: Boolean = false,
	bluff: Boolean = false,
	findOwn: Option[Int] = None,
	nonTargetFinessed: Boolean = false,
	noLayer: Boolean = false,
	preferOwn: Boolean = false,
	insertingInto: Option[Seq[Int]] = None,
	isTrashPush: Boolean = false,
	forTrashFinesse: Boolean = false
):
	inline def noDefer: Boolean = isTrashPush

def findKnownConn(ctx: ClueContext, id: Identity, finalId: Identity, ignore: FastBitSet, opts: ConnectOpts): Option[Connection] =
	val ClueContext(prev, game, action, _) = ctx
	val (common, state) = (game.common, game.state)
	val giver = action.giver
	val findOwn = opts.findOwn.isDefined

	// Try looking for a [r1, r2] card that can be disproved if someone else doesn't play
	val ownPlay = if !opts.preferOwn then None else
		var wcExists = false

		lazy val waitingConnIds = game.waiting.foldLeft(IdentitySet.empty): (acc, wc) =>
			val conn = wc.connections.find(!_.hidden).get
			val valid =
				conn.reacting != state.ourPlayerIndex &&
				game.xmeta(conn.order).fStatus.contains(FStatus.PossiblyOn(state.ourPlayerIndex))

			if valid then
				acc.union(conn.ids)
			else
				acc

		state.ourHand.find: o =>
			!ignore.contains(o) &&
			common.thoughts(o).possible.contains(id) &&
			common.thoughts(o).inferred.forall: i =>
				state.isPlayable(i) || {
					val valid = i.prev.exists(waitingConnIds.contains)

					if valid then
						wcExists = true

					valid
				}
			&& wcExists
		.map: o =>
			KnownConn(state.ourPlayerIndex, o, id)

	if ownPlay.isDefined then
		return ownPlay

	val globallyKnown = state.heldOrders.findSome: o =>
		// Check whether the giver knows their card isn't a crit that they are currently cluing
		lazy val asymmetricKnown =
			state.holderOf(o) == giver &&
			state.isCritical(finalId) &&
			common.thoughts(o).inferred.forall: i =>
				i == id || i == finalId

		val validKnown =
			!ignore.contains(o) &&
			game.state.deck(o).matches(id, assume = !game.common.thoughts(o).reset) &&
			game.me.thoughts(o).possible.contains(id) &&
			(common.thoughts(o).matches(id, infer = true) || asymmetricKnown) &&
			!game.meta(o).hidden &&
			!game.xmeta(o).fStatus.contains(FStatus.PossiblyOn(giver)) &&
			(game.assumePlays || game.isDefinite(o)) &&
			!common.isLinked(state, o)

		Option.when(validKnown)(KnownConn(state.holderOf(o), o, id))

	if globallyKnown.isDefined then
		return globallyKnown

	val promised = common.links.findSome: link =>
		val matching = link.matchesP:
			case Link.Promised(orders, i, _) => i == id
			case Link.Sarcastic(orders, i)   => i == id

		Option.when(matching):
			val order = link.getOrders.head
			PlayableConn(state.holderOf(order), order, id, linked = link.getOrders.toList)

	if promised.isDefined then
		return promised

	// Log.info(s"finding known ${state.logId(id)} ${ignore.fmt} ${common.linkedOrders(state)} $findOwn")

	lazy val hypoPlayIds = common.hypoPlays.foldLeft(IdentitySet.empty): (acc, o) =>
		game.common.thoughts(o).id(infer = true).fold(acc): i =>
			if state.deck(o).matches(i, assume = true) then
				acc.union(i)
			else
				acc

	def validPlayable(playerIndex: Int, order: Int) =
		!ignore.contains(order) &&
		common.thoughts(order).inferred.contains(id) &&
		!game.xmeta(order).fStatus.contains(FStatus.PossiblyOn(giver)) &&
		(game.assumePlays || game.isDefinite(order)) && {
			common.orderKp(game, order, excludeTrash = true) || {
				// Mimic common.orderPlayable, except we can also try playing previously-known unrelated plays
				!game.meta(order).trash &&
				!common.isLinked(state, order, unpromisedOnly = true) && {
					val poss = common.thoughts(order).possibilities.difference(state.trashSet)

					poss.nonEmpty && poss.difference(state.playableSet).forall: i =>
						(state.playStacks(i.suitIndex) + 1 until i.rank).forall: rank =>
							hypoPlayIds.contains(Identity(i.suitIndex, rank))
				}
			}
		} &&
		!(	// Don't connect on our unknown playables for an id matching the focus:
			// giver would be bad touching
			playerIndex == state.ourPlayerIndex &&
			state.deck(ctx.focusResult.focus).id().contains(id)
		)

	// Visible and going to be played (excludes giver)
	val playable = state.hands.zipWithIndex.findSome: (hand, playerIndex) =>
		if playerIndex == giver then None else
			val playables = hand.filter(validPlayable(playerIndex, _))
			val playableOrder =
				playables.filter: p =>
					state.deck(p).matches(id, assume = game.allowFindOwn && findOwn) &&
					game.me.thoughts(p).possible.contains(id) &&
					game.isTouched(p)
				.minByOption: p =>
					// Prefer playing the option with the most info first
					val thought = game.common.thoughts(p)
					thought.infoLock.getOrElse(thought.possibilities).length

			playableOrder.map(PlayableConn(playerIndex, _, id, linked = playables.toList))

	if playable.isDefined then
		return playable

	val playLinked = common.playLinks.findSome: link =>
		val o = link.target
		val playerIndex = state.holderOf(o)
		val play =
			!ignore.contains(o) &&
			playerIndex != giver &&
			state.deck(o).clued &&
			common.thoughts(o).inferred.contains(id) &&
			state.deck(o).matches(id, assume = game.allowFindOwn && findOwn) &&
			game.me.thoughts(o).possible.contains(id)

		Option.when(play):
			PlayableConn(playerIndex, o, id, linked = List(o))

	if playLinked.isDefined then
		return playLinked

	val assumeKnown = state.hands(giver).findSome: o =>
		// Maybe someone clued 2 to us and the giver knows their 1s must connect
		val playLink = common.playLinks.find(pl => pl.orders.contains(o) && state.ourHand.contains(pl.target))

		// Maybe someone clued a colour to us (in an omni variant) and the giver knows their 1 must connect
		val waitingConn = game.waiting.find: wc =>
			val giverConn = wc.connections.indexWhere(c => c.order == o && c.ids.length == 1 && c.ids.contains(id))

			giverConn != -1 &&
			wc.giver != giver &&
			(wc.connections.drop(giverConn + 1).exists(_.reacting == state.ourPlayerIndex) || wc.receiver == state.ourPlayerIndex)

		val play =
			!ignore.contains(o) &&
			state.deck(o).clued &&
			(playLink.isDefined || waitingConn.isDefined) &&
			common.thoughts(o).inferred.contains(id) &&
			state.deck(o).matches(id)

		Option.when(play):
			PlayableConn(giver, o, id, linked = playLink.map(_.orders).getOrElse(Nil))

	assumeKnown

def findUnknownConnecting(ctx: ClueContext, reacting: Int, id: Identity, connected: FastBitSet, ignore: FastBitSet, opts: ConnectOpts): Option[Connection] =
	val ClueContext(prev, game, action, _) = ctx
	val (state, level) = (game.state, game.level)
	val ClueAction(giver, receiver, _, _) = action

	// val flags = List(
	// 	opts.findOwn.map(own => s"own ($own)"),
	// 	Option.when(opts.noLayer)("no layer"),
	// 	opts.insertingInto.map(i => s"inserting into $i"),
	// 	Option.when(opts.bluff)("bluff")
	// ).flatten.mkString(", ")
	// Log.info(s"finding unknown connecting for ${state.logId(id)} (${state.names(reacting)}), ${connected.fmt}, flags: [$flags]")

	if opts.bluff then
		val clued = prev.common.findClued(prev, reacting, id, ignore.union(connected))
		val matched = clued.find(state.deck(_).matches(id, assume = opts.findOwn.isDefined))

		return matched.map: order =>
			PlayableConn(reacting, order, id, linked = clued.toList)

	val cluedDupe = state.hands.zipWithIndex.exists: (hand, i) =>
		i != giver && hand.exists(o => prev.state.deck(o).clued && state.deck(o).matches(id))

	val ownDupe = reacting == state.ourPlayerIndex &&
		(state.deck(ctx.focusResult.focus).id().contains(id) || cluedDupe)

	def tryPrompt(order: Int) =
		val knownId = opts.findOwn.fold(state.deck(order).id()) { own =>
			val thought = game.players(own).thoughts(order)
			thought.id(infer = !thought.reset)
		}.orElse(Option.when(game.future(order).length == 1)(game.future(order).head))

		knownId match
			case None =>
				val validOwn = !ownDupe && opts.findOwn.exists: own =>
					val thought = game.players(own).thoughts(order)
					(if thought.reset then thought.possible else thought.possibilities).contains(id) &&
					game.future(order).contains(id)

				Option.when(validOwn)(PromptConn(reacting, order, id))

			case Some(promptId) =>
				if promptId == id then
					Option.when(!ownDupe)(PromptConn(reacting, order, id))

				else if !opts.noDefer && level >= Level.IntermediateFinesses && state.isPlayable(promptId) && state.isInverted(promptId) == state.isInverted(id) then
					if game.common.orderPlayable(game, order, excludeTrash = true) then
						Some(PlayableConn(reacting, order, promptId, hidden = true))
					else
						Some(PromptConn(reacting, order, promptId, hidden = true))

				else
					// Log.warn(s"wrong prompt on ${state.logId(order)} $order, stacks ${state.playStacks}")
					None

	// Need to use 'game' to exclude non-omni cards after a colour clue
	// But we also can't use newly clued cards
	val prompt = game.common.findPrompt(game, reacting, id, connected, ignore.union(state.hands(reacting).filter(!prev.state.deck(_).clued)))

	if !opts.forTrashFinesse && prompt.exists(!rainbowMismatch(prev, game, action, id, _)) then
		return tryPrompt(prompt.get)

	// Need to use 'game' to exclude newly clued cards
	val potentialFinesse = game.findFinesseId(
		reacting,
		id,
		connected,
		ignore,
		overrideLayer = opts.insertingInto.exists(_.exists(prev.state.hands(reacting).contains))
	)

	// Try prompting a wrongly-ranked pink card
	val tryPinkPrompt = state.variant.pinkish &&
		!opts.forTrashFinesse &&
		potentialFinesse.forall: f =>
			if level < Level.Bluffs then
				!game.common.thoughts(f).possible.intersect(state.playableSet).exists: i =>
					state.variant.suits(i.suitIndex).pinkish
			else
				game.common.thoughts(f).possible.intersect(state.playableSet).isEmpty

	if tryPinkPrompt then
		val pinkPrompt = prev.common.findPrompt(prev, reacting, id, connected, ignore, forcePink = true)
		val pinkPromptConn = pinkPrompt.filter(!prompt.contains(_)).flatMap(tryPrompt)

		if pinkPromptConn.isDefined then
			return pinkPromptConn

	if cluedDupe then
		// Log.warn(s"disallowed finesse, ${state.logId(id)} already clued")
		return None

	// Try to insert into an earlier finesse
	val cantInsert = game.level < Level.IntermediateFinesses ||
		!opts.findOwn.contains(reacting) ||
		state.isInverted(id) ||
		potentialFinesse.exists(game.common.thinksInverted(state, _))

	val insertingInto = if cantInsert then None else
		val prevHand = state.hands(reacting).dropWhile: f =>
			game.meta(f).status != CardStatus.Finessed ||
			game.future(f).length == 1

		if prevHand.isEmpty then None else
			// Checks whether all inserting orders can be placed
			def insertable(hypo: HGroup, insertOrders: Seq[Int]): Boolean =
				insertOrders.foldLeftOpt(connected): (newConnected, o) =>
					val finesseIds = hypo.xmeta(o).finesseIds.get
					val nextFinesse = hypo.findFinesse(reacting, newConnected, ignore)

					// Log.info(s"checking that $o (${finesseIds.fmt(state)}) can be shifted to $nextFinesse (${nextFinesse.map(hypo.common.strPoss(hypo.state, _))})")

					// At least one id is possible on the next card on finesse position
					val possible = nextFinesse.exists(o => hypo.future(o).intersect(hypo.common.thoughts(o).possible).intersect(finesseIds).nonEmpty)

					Either.cond(possible, newConnected.incl(nextFinesse.get), FastBitSet.empty)
				.nonEmpty

			def canInsert(prevHand: Vector[Int], insertOrders: Seq[Int], firstInsert: Boolean): Boolean =
				prevHand.nonEmpty && insertOrders.nonEmpty && {
					val replacement = prevHand.head
					val possibleIds = if firstInsert then game.xmeta(replacement).finesseIds.get else game.common.thoughts(replacement).possible

					// Log.info(s"trying to insert ${state.logId(id)} at $replacement with prev hand $prevHand, shifting $insertOrders ${possibleIds.fmt(state)}")

					!ignore.contains(replacement) &&
					possibleIds.contains(id) &&
					insertable(game.withState(s => s.copy(hands = s.hands.updated(reacting, prevHand.tail))), insertOrders)
				}

			opts.insertingInto match
				case None =>
					val insertOrders = prevHand.filter(o => game.meta(o).status == CardStatus.Finessed && !game.meta(o).hidden)
					Option.when(canInsert(prevHand, insertOrders, firstInsert = true)):
						(prevHand.head, insertOrders)

				case Some(insertOrders) =>
					val prevHand2 = state.hands(reacting).dropWhile(_ > insertOrders.head)
					Option.when(canInsert(prevHand2, insertOrders, firstInsert = false)):
						(prevHand2.head, insertOrders)

	val knownLayeredIds = potentialFinesse.flatMap: f =>
		val future = game.future(f)
		val playableIds = future.intersect(game.state.playableSet)

		Option.when(!future.contains(id) && playableIds.nonEmpty)(playableIds)

	// We previously inserted, but we can't insert any more: leave a spot for the replacements
	val finesse =
		if opts.insertingInto.isDefined && insertingInto.isEmpty then
			val insertOrders = opts.insertingInto.get
			val prevHand = state.hands(reacting).dropWhile(_ > insertOrders.head)
			val hypo = prev.withState(s => s.copy(hands = s.hands.updated(reacting, prevHand)))

			val newConnected = (0 until insertOrders.length).foldLeftOpt(connected): (newConnected, _) =>
				hypo.findFinesse(reacting, newConnected, ignore) match
					case None => Left(FastBitSet.empty)
					case Some(f) => Right(newConnected.incl(f))

			if newConnected.isEmpty then None else
				game.findFinesseId(reacting, id, newConnected, ignore, overrideLayer = insertOrders.exists(prev.state.hands(reacting).contains))
		else
			potentialFinesse

	finesse.flatMap(state.deck(_).id()) match
		case _ if finesse.exists(o => game.future(o).length < game.common.thoughts(o).possible.length) =>
			val inverted = state.isInverted(id)
			val possibleIds = if inverted then state.trashSet.union(state.playableSet.filter(state.isInverted)) else state.playableSet
			val futureIds = game.future(finesse.get).intersect(possibleIds)

			if futureIds.isEmpty then
				// Log.warn(s"future knowledge of ${finesse.get} is [${game.future(finesse.get).fmt(state)}], but all unplayable!")
				None
			else
				val fKind =
					if !opts.assumeTruth && futureIds.exists(validBluff(game, action, _, reacting, connected)) then
						FinesseKind.Bluff
					else if futureIds.isExactly(id) then
						FinesseKind.True
					else
						FinesseKind.Hidden

				Option.when(!opts.noDefer || fKind != FinesseKind.Hidden):
					FinesseConn(reacting, finesse.get, futureIds.toList, fKind, inverted = inverted)

		case None if !opts.noDefer && finesse.isDefined && knownLayeredIds.isDefined =>
			Some(FinesseConn(reacting, finesse.get, knownLayeredIds.get.toList, FinesseKind.Hidden))

		case _ if insertingInto.isDefined =>
			val (order, inserts) = insertingInto.get
			Some(PlayableConn(reacting, order, id, insertingInto = Some(inserts)))

		case None if opts.findOwn.isDefined && finesse.isDefined =>
			if prev.meta(finesse.get).status == CardStatus.Finessed && !prev.common.thoughts(finesse.get).reset && game.common.thoughts(finesse.get).reset then
				// Attempted to replace this finessed card with a new finessed card: this player cannot be asked to play any cards
				None
			else
				val thought = game.players(opts.findOwn.get).thoughts(finesse.get)
				val finesseIds = game.xmeta(finesse.get).finesseIds

				if finesseIds.exists(!_.contains(id)) then
					Option.when(!opts.noDefer):
						FinesseConn(reacting, finesse.get, thought.inferred.toList, FinesseKind.Hidden)
				else
					val bluffableIds =
						if opts.assumeTruth then IdentitySet.empty
						else thought.inferred.filter: i =>
							state.isPlayable(i) &&
							validBluff(game, action, i, reacting, connected)

					val hiddenLayer =
						!opts.noDefer && (
							game.meta(finesse.get).status == CardStatus.Finessed || (
								!opts.noLayer &&
								level >= Level.IntermediateFinesses &&
								!state.isInverted(id) &&
								thought.id(infer = true).exists(i => i != id && state.isPlayable(i) && !state.isInverted(i))
							)
						)

					val trueFinesse = thought.infoLock.getOrElse(thought.possible).contains(id) &&
						thought.matches(id, assume = true) &&
						(if opts.noDefer then thought.inferred.contains(id) else thought.possibilities.contains(id) || hiddenLayer)

					Option.when(trueFinesse || bluffableIds.nonEmpty):
						val certain = state.hands(giver).exists: o =>
							val card = state.deck(o)
							card.matches(id) && card.clued

						val fKind =
							if !opts.assumeTruth && bluffableIds.nonEmpty then
								// if !thought.possible.contains(id) then FinesseKind.Bluff else FinesseKind.PossiblyBluff
								FinesseKind.Bluff
							else if certain then
								FinesseKind.Certain
							else if !thought.possibilities.contains(id) then
								FinesseKind.Hidden
							else
								FinesseKind.True

						val ids = if trueFinesse then
							List(thought.id(infer = true).getOrElse(id))
						else
							game.common.thoughts(finesse.get).inferred.filter: i =>
								state.isPlayable(i) &&
								validBluff(game, action, i, reacting, connected)
							.union(id)
							.toList

						FinesseConn(reacting, finesse.get, ids, fKind)

		case None => None

		case Some(finesseId) if finesseId == id =>
			if level == 1 && !inBetween(state.numPlayers, reacting, giver, receiver) then
				Log.warn(s"found non-forward finesse ${state.logId(id)} in ${state.names(reacting)}'s hand at lv 1!")
				None
			else
				val possiblyBluff = !opts.assumeTruth &&
					validBluff(game, action, finesseId, reacting, connected)

				Some(FinesseConn(reacting, finesse.get, List(id), fKind = if possiblyBluff then FinesseKind.Bluff else FinesseKind.True))

		case Some(finesseId) =>
			if Vector(CardStatus.GentlemansDiscard, CardStatus.Sarcastic).contains(game.meta(finesse.get).status) && state.isPlayable(finesseId) && state.isInverted(finesseId) == state.isInverted(id) then
				Option.when(!opts.noDefer)(PlayableConn(reacting, finesse.get, finesseId, hidden = true))
			else
				val possiblyBluff = !opts.assumeTruth &&
					validBluff(game, action, finesseId, reacting, connected)

				if opts.findOwn.exists(i => i != state.ourPlayerIndex && game.players(i).thoughts(finesse.get).possible.contains(id)) then
					Some(FinesseConn(reacting, finesse.get, List(id), fKind = if possiblyBluff then FinesseKind.Bluff else FinesseKind.True))

				else if !opts.noLayer && !opts.noDefer && level >= Level.IntermediateFinesses && state.isPlayable(finesseId) && state.isInverted(finesseId) == state.isInverted(id) then
					if game.meta(finesse.get).status == CardStatus.Finessed && game.isDefinite(finesse.get) then
						Some(PlayableConn(reacting, finesse.get, finesseId, hidden = true))
					else
						// TODO: Check in resolver that we don't give uncertain finesses or likely dupes
						// Giver cannot give a layered finesse when they have a card matching the desired id
						val uncertainFinesse = !possiblyBluff &&
							state.hands(giver).exists(o => state.deck(o).clued && game.players(giver).thoughts(o).inferred.contains(id))

						val orangeFib = state.isInverted(id) && !state.isInverted(finesseId)

						if uncertainFinesse then
							Log.warn(s"disallowed hidden finesse on ${state.names(reacting)}, ${state.logId(id)} could be duplicated in giver's hand")
							None
						else if orangeFib then
							Log.warn("disallowed bluff when the focus is an orange card!")
							None
						else
							Some(FinesseConn(reacting, finesse.get, List(finesseId), fKind = if possiblyBluff then FinesseKind.Bluff else FinesseKind.Hidden))

				else
					None

def findSingleConn(ctx: ClueContext, reacting: Int, id: Identity, connCtx: ConnectContext, opts: ConnectOpts, connections: List[Connection] = Nil): Option[List[Connection]] =
	val ClueContext(prev, game, action, _) = ctx
	val state = game.state
	val ClueAction(giver, receiver, _, _) = action

	lazy val allVisible =
		val remaining = state.cardCount(id.toOrd) - state.baseCount(id.toOrd)

		// Everyone between giver and reacting must be able to see them,
		// otherwise they will try to react
		val visible = playersUntil(state.numPlayers, state.nextPlayerIndex(reacting), giver)
			.summing(state.hands(_).count(state.deck(_).matches(id)))

		remaining == visible

	val skip = reacting == giver ||
		opts.knownOnly.contains(reacting) ||
		(reacting == receiver && connCtx.looksDirect && !allVisible) ||
		(connCtx.thinksStall.contains(reacting) && {	// might not think stall if a clue exists in our hand
			giver == state.ourPlayerIndex ||
			state.ourHand.forall: o =>
				state.deck(o).clued || game.me.orderKt(game, o)
		})

	// TODO: When resolving, disallow prompting/finessing a player that may need to prove sth to us
	if skip then
		// Log.info(s"skipping ${state.names(reacting)}, giver $giver receiver $receiver $connCtx ${opts.knownOnly.fmt}")
		None
	else
		findUnknownConnecting(ctx, reacting, id, connCtx.connected, connCtx.ignore, opts) match
			case None => None

			// Try again
			case Some(conn) if conn.hidden =>
				if opts.forTrashFinesse then
					None
				else
					val selfClandestine = reacting == receiver &&
						conn.ids.head.next.exists(game.common.thoughts(ctx.focusResult.focus).possible.contains) &&
						// Someone else finessing will prove this is a clandestine self.
						!opts.nonTargetFinessed

					if selfClandestine then
						// Log.warn("illegal clandestine self-finesse!")
						None
					else
						val hypo = state.deck(conn.order).id().orElse(Option.when(conn.ids.length == 1)(conn.ids.head))
							.fold(game)(id => game.withState(_.withPlay(id)).elim(skipHypoStacks = true))

						val newConnCtx = connCtx.copy(connected = connCtx.connected.incl(conn.order))
						findSingleConn(ctx.copy(game = hypo), reacting, id, newConnCtx, opts, conn +: connections)

			case Some(conn) =>
				Some((conn +: connections).reverse)

def findConnecting(ctx: ClueContext, id: Identity, finalId: Identity, connCtx: ConnectContext, opts: ConnectOpts): Option[List[Connection]] =
	val ClueContext(prev, game, action, _) = ctx
	val state = game.state
	val ClueAction(giver, receiver, _, _) = action

	// Log.highlight(Console.GREEN, s"find connecting ${state.logId(id)}")

	if state.baseCount(id.toOrd) == state.cardCount(id.toOrd) then
		Log.info(s"all ${state.logId(id)} in trash!")
		return None

	val known = findKnownConn(ctx, id, finalId, connCtx.ignore.union(connCtx.connected), opts)

	if known.isDefined then
		return Some(known.toList)

	val mustPassback = game.common.thoughts(ctx.focusResult.focus).inferred.exists: i =>
		i.suitIndex != id.suitIndex &&
		state.playStacks(i.suitIndex) <= state.playStacks(id.suitIndex)

	val connPlayerOrder =
		if mustPassback then
			List(
				List(receiver),	// first, try without layered
				(0 until state.numPlayers)
					.map(i => (giver - i - 1 + state.numPlayers) % state.numPlayers)
					.filterNot(_ == receiver),
				List(receiver),	// allow self-layered if no one will fix a self-clandestine
			).flatten
		else
			(1 until state.numPlayers).map(i => (giver - i + state.numPlayers) % state.numPlayers)

	connPlayerOrder.zipWithIndex.findSome: (reacting, i) =>
		findSingleConn(ctx, reacting, id, connCtx, opts.copy(noLayer = opts.noLayer || (mustPassback && i == 0)))

def connect(ctx: ClueContext, id: Identity, looksDirect: Boolean, thinksStall: FastBitSet, assumeTruth: Boolean = false, ignoreKnown: FastBitSet = FastBitSet.empty, findOwn: Option[Int] = None, preferOwn: Boolean = false, forTrashFinesse: Boolean = false): List[FocusPossibility] =
	val ClueContext(prev, game, action, _) = ctx
	val ClueAction(giver, receiver, _, clue) = action
	val state = game.state
	val FocusResult(focus, _, positional) = ctx.focusResult
	val isTrashPush = positional.contains(Positional.TrashPush)

	// Log.highlight(Console.MAGENTA, s"trying to connect ${state.logId(id)}${if (looksDirect) " (looks direct)" else ""} $findOwn")

	val targetRank = if forTrashFinesse then id.rank + 1 else id.rank

	def loop(hypo: HGroup, nextRank: Int, connections: List[Connection], connCtx: ConnectContext, opts: ConnectOpts): List[(Either[List[Connection], List[Connection]], Boolean)] =
		if nextRank >= targetRank then
			return List((Right(connections), opts.bluff))

		val nextId = Identity(id.suitIndex, nextRank)
		val newCtx = ctx.copy(game = hypo)

		val (stepConnCtx, stepOpts) =
			if !opts.isTrashPush then
				(connCtx, opts)
			else
				val lastPlayer = connections.lastOption.map(_.reacting).getOrElse(giver)
				val outOfOrder = playersUntil(state.numPlayers, receiver, lastPlayer, inclusive = true).toList
				(
					connCtx.copy(ignore = connCtx.ignore.union(outOfOrder.flatMap(state.hands(_)))),
					opts.copy(knownOnly = opts.knownOnly.union(outOfOrder))
				)

		def seekOwn(playerIndex: Int) =
			val ownOpts = stepOpts.copy(findOwn = Some(playerIndex))
			val known = findKnownConn(newCtx, nextId, id, stepConnCtx.ignore.union(stepConnCtx.connected), ownOpts)

			// See if we need to correct based on future information
			known match
				case Some(c @ PlayableConn(reacting, order, id, linked, hidden, _)) =>
					if linked.forall(!game.future(_).contains(id)) then
						val playableIds = game.future(order).intersect(state.playableSet)

						if playableIds.isEmpty then None else
							Log.highlight(Console.CYAN, s"playable conn ($order) is known to not match in the future, finding again")
							val unknown = findSingleConn(newCtx, playerIndex, nextId, stepConnCtx.copy(connected = stepConnCtx.connected.incl(order)), ownOpts)
							unknown.map(c.copy(id = playableIds.head) +: _)
					else
						Some(List(c))
				case Some(conn) => Some(List(conn))
				case None =>
					findSingleConn(newCtx, playerIndex, nextId, stepConnCtx, ownOpts)

		val possibleConns =
			if opts.preferOwn then
				List(seekOwn(state.ourPlayerIndex), findConnecting(newCtx, nextId, id, stepConnCtx, stepOpts)).flatten
			else
				findConnecting(newCtx, nextId, id, stepConnCtx, stepOpts)
				.orElse(findOwn.flatMap(seekOwn))
				.toList

		if possibleConns.isEmpty then
			// Log.info(s"failed connection to ${state.logId(id)}: ${state.logConns(connections, nextId)} $findOwn")
			return List((Left(connections), opts.bluff))

		else
			possibleConns.flatMap: conns =>
				// Log.info(s"found conns ${state.logConns(conns)} $findOwn")

				val newGame = conns.foldLeft(hypo): (acc, conn) =>
					acc.state.deck(conn.order).id()
						.orElse(Option.when(conn.ids.length == 1)(conn.ids.head))
						.fold(acc): i =>
							val playAction = PlayAction(state.holderOf(conn.order), conn.order, Some(i))
							val level = Logger.level

							Logger.setLevel(LogLevel.Error.min(level))

							// Resolve wcs after playing the card
							val res = acc.onPlay(playAction)
								.pipe(refreshWCs(acc, _, playAction, hypo = Some(giver)))

							Logger.setLevel(level)
							res

				val newConnCtx = connCtx.copy(
					looksDirect = connCtx.looksDirect && {
						(clue.kind == ClueKind.Colour && nextId.next.exists(game.common.thoughts(focus).possible.contains)) ||
						positional.isDefined ||
						!conns.existsM:
							case f: FinesseConn => f.reacting != receiver && !f.hidden
							case f: PromptConn  => f.reacting != receiver && !f.hidden
					},
					connected = connCtx.connected.union(conns.map(_.order))
				)

				val newOpts = opts.copy(
					bluff = opts.bluff || conns.exists(_.isPossiblyBluff),
					nonTargetFinessed = opts.nonTargetFinessed || conns.exists(c => c.isInstanceOf[FinesseConn] && c.reacting != receiver),
					insertingInto = opts.insertingInto.orElse(conns.collectFirst { case c: PlayableConn if c.insertingInto.isDefined => c.insertingInto.get })
				)

				val validAltBluff =
					!forTrashFinesse &&
					connections.isEmpty &&
					ignoreKnown.isEmpty && {
						isIntermediateBluffTarget(prev, game, action, id, focus) ||
						validFillInBluff(prev, game, focus)
					} &&
					conns.exists(_.isPossiblyBluff)

				if validAltBluff then
					List((Right(conns), true))
				else
					loop(newGame, nextRank + 1, connections ++ conns, newConnCtx, newOpts)

	val ignore = ignoreKnown
		// Assume mud clues aren't selfish
		.when(_ => ctx.focusResult.positional.contains(Positional.Mud))(_.union(state.hands(giver)))
		// Newly clued cards from this clue cannot connect to prove the focus is trash
		.when(_ => forTrashFinesse)(_.union(action.orders.filter(!prev.state.deck(_).clued)))

	val unconfirmedTrash = state.heldOrders.filter(prev.provingTrash(_, giver, findOwn))
	val noDeferIgnore =
		if !isTrashPush then FastBitSet.empty
		else prev.state.hands.foldLeft(FastBitSet.empty): (acc, hand) =>
			hand.filter(prev.isBlindPlaying).minByOption(prev.xmeta(_).turnFinessed.getOrElse(99)) match
				case None    => acc
				case Some(f) => acc.union(FastBitSet.from(hand).excl(f))

	val initialConnCtx = ConnectContext(
		looksDirect = looksDirect,
		thinksStall = thinksStall,
		connected = FastBitSet.single(focus),
		ignore = ignore.union(unconfirmedTrash).union(noDeferIgnore)
	)
	val initialOpts = ConnectOpts(
		assumeTruth = assumeTruth || isTrashPush,
		preferOwn = preferOwn,
		isTrashPush = isTrashPush,
		forTrashFinesse = forTrashFinesse
	)

	loop(game, state.playStacks(id.suitIndex) + 1, Nil, initialConnCtx, initialOpts).flatMap:
		case (Left(_), bluffed) =>
			val truthConns =
				if game.level >= Level.Bluffs && !assumeTruth && bluffed then
					Log.highlight(Console.MAGENTA, "bluff connection failed, retrying true finesse")
					connect(ctx, id, looksDirect, thinksStall, assumeTruth = true, findOwn = findOwn, ignoreKnown = ignore, preferOwn = preferOwn, forTrashFinesse = forTrashFinesse)
				else
					List.empty

			if truthConns.nonEmpty then
				truthConns
			// NOTE: This appears to be a bad dupe tech inclusion, see test "doesn't give a bad duplicitous blind-play".
			// else if conns.existsM { case _: KnownConn => true } then
			// 	val newIgnore = ignore.incl(conns.collectFirst { case c: KnownConn => c.order }.get)
			// 	Log.info(s"trying again without ${newIgnore.fmt}")
			// 	connect(ctx, id, looksDirect, thinksStall, ignoreKnown = newIgnore, findOwn = findOwn, assumeTruth = assumeTruth, preferOwn = preferOwn, forTrashFinesse = forTrashFinesse)
			else
				List.empty

		case (Right(conns), _) if forTrashFinesse =>
			findTrashFinesses(ctx, conns, ambiguous = preferOwn)

		case (Right(conns), _) =>
			val symmetric = !state.deck(focus).matches(id, assume = receiver == state.ourPlayerIndex) ||
				!game.players(receiver).thoughts(focus).possible.contains(id) ||
				// Newly touching a visible dupe
				(!prev.isTouched(focus) && visibleFind(state, prev.players(giver), id, infer = true, excludeOrder = focus).exists(prev.isTouched)) ||
				hasSymmetricConn(game, conns) ||
				conns.exists(c => prev.provingTrash(c.order, giver))

			val finalizedConns = finalizeConns(conns, givenByUs = giver == state.ourPlayerIndex)

			Log.info(s"found connections: ${state.logConns(finalizedConns, id)}${if symmetric then " (symmetric)" else ""}${if preferOwn then " (ambiguous)" else ""}")
			Some(RegularFP(id, finalizedConns, symmetric, ambiguous = preferOwn))

def hasSymmetricConn(game: HGroup, conns: Seq[Connection]): Boolean =
	val state = game.state
	def matchesIds(order: Int, ids: List[Identity]) =
		state.deck(order).id() match
			case Some(i) => ids.contains(i)
			case None => ids.exists(game.future(order).contains)

	conns.exists:
		case conn: PlayableConn =>
			if conn.linked.isEmpty then
				!matchesIds(conn.order, conn.ids)
			else
				conn.linked.forall(!matchesIds(_, conn.ids))
		case conn: FinesseConn if conn.isBluff =>
			// A bluff doesn't have to match the actual id
			false
		case conn =>
			!matchesIds(conn.order, conn.ids)

/** Counts copies of `id` visible to all three clue participants (giver, bob, and receiver):
  * cards in a 4th/5th player's hand are visible to all three, whereas cards in giver/bob/receiver's
  * hands are only mutually known if commonly known.
  */
private def visibleToAllParticipants(game: HGroup, action: ClueAction, focus: Int, id: Identity): Int =
	val (common, state) = (game.common, game.state)
	val giver = action.giver
	val bob = state.nextPlayerIndex(giver)
	val receiver = action.receiver

	state.baseCount(id.toOrd) + (0 until state.numPlayers).summing: p =>
		state.hands(p).count: o =>
			if o == focus then false
			else if p == giver || p == bob || p == receiver then
				common.thoughts(o).matches(id)
			else
				state.deck(o).matches(id) || common.thoughts(o).matches(id)

/** Identities in `common.thoughts(focus).possible` still possible in mutual empathy of giver, bob, and receiver. */
def participantEmpathyPoss(game: HGroup, action: ClueAction, focus: Int): IdentitySet =
	game.common.thoughts(focus).possible.filter: id =>
		visibleToAllParticipants(game, action, focus, id) < game.state.cardCount(id.toOrd)

/** Whether we are a 4th/5th player (neither giver, bob, nor receiver) whose own hand could hide
  * all remaining copies of every identity in `ids`.
  */
def explainedByOwnHand(game: HGroup, action: ClueAction, focus: Int, ids: IdentitySet): Boolean =
	val state = game.state
	val giver = action.giver
	val bob = state.nextPlayerIndex(giver)
	val receiver = action.receiver

	state.ourPlayerIndex != giver &&
	state.ourPlayerIndex != bob &&
	state.ourPlayerIndex != receiver &&
	ids.nonEmpty &&
	ids.forall: id =>
		val missing = state.cardCount(id.toOrd) - visibleToAllParticipants(game, action, focus, id)
		missing > 0 && state.ourHand.count(game.me.thoughts(_).possible.contains(id)) >= missing

def findTrashFinesses(ctx: ClueContext, connections: List[Connection], ambiguous: Boolean = false): List[FocusPossibility] =
	val ClueContext(prev, game, action, _) = ctx
	val (common, state) = (game.common, game.state)
	val ClueAction(giver, receiver, orders, _) = action
	val focus = ctx.focusResult.focus
	val focusThoughts = common.thoughts(focus)

	if game.level < Level.TrashMoves || isTrashClue(prev, game, action, focus) || !connections.exists(_.isInstanceOf[FinesseConn]) || connections.exists(_.hidden) then
		return Nil

	// The first unknown play must come from another player.
	if connections.find(c => c.isInstanceOf[FinesseConn] || c.isInstanceOf[PromptConn]).exists(_.reacting == receiver) then
		return Nil

	@annotation.tailrec
	def advance(beforePlays: Iterator[Int], conns: List[Connection], lastConn: Option[Connection] = None, count: Int = 0): (Option[Connection], Int) =
		if beforePlays.isEmpty then
			(lastConn, count)
		else
			conns match
				case conn :: rest if !prev.state.hands(conn.reacting).exists(prev.isBlindPlaying) =>
					// Try advancing until the current reacting player
					val newBeforePlays = beforePlays.dropWhile(_ != conn.reacting)

					// Current reacting player isn't before the receiver
					if newBeforePlays.isEmpty then
						(lastConn, count)
					else
						// Skip the current reacting player
						advance(newBeforePlays.drop(1), rest, Some(conn), count + 1)
				case _ => (lastConn, count)

	val beforePlays = playersUntil(state.numPlayers, state.nextPlayerIndex(giver), receiver)
	val (lastConn, beforeCount) = advance(beforePlays, connections)

	// If there are plays before the target, check if the play would prove it trash.
	val playablesRemaining =
		val base = participantEmpathyPoss(game, action, focus).difference(state.trashSet)
		lastConn match
			case None =>
				base
			case Some(conn) if connections.head.isBluff =>
				// If we have a bluff connection, we can only eliminate immediate playables or connecting matching ranks.
				base.filter: id =>
					!state.isPlayable(id) &&
					!conn.ids.forall(cid => cid.suitIndex == id.suitIndex && cid.rank >= id.rank)
			case Some(conn) =>
				// Otherwise, we can rule out anything that doesn't follow the connection.
				base.filter: id =>
					!conn.ids.forall(cid => cid.suitIndex != id.suitIndex || cid.rank >= id.rank)

	val noConnectingPlay = playablesRemaining.isEmpty || explainedByOwnHand(game, action, focus, playablesRemaining)
	val tfConnections = finalizeConns(connections, givenByUs = giver == state.ourPlayerIndex)

	def trashWithReverse(revConns: List[Connection]) =
		val revFinesseIds = revConns.foldLeft(IdentitySet.empty): (a, c) =>
			c match
				case f: FinesseConn => a.union(f.ids)
				case _ => a

		focusThoughts.possible.intersect(state.trashSet.union(revFinesseIds))

	val validReverse = !tfConnections.exists(_.isPossiblyBluff) && {
		val revTrash = trashWithReverse(tfConnections)

		// The target knows their card must either be trash or match a reverse finesse play, or
		val cardMatchesLastPlay = focusThoughts.possible.forall(revTrash.contains)

		// there is only one playable card and we might have it in our hand.
		lazy val playableIds = focusThoughts.inferred.filter: id =>
			!revTrash.contains(id) &&
			!tfConnections.exists(conn => conn.ids.length == 1 && conn.ids.head == id)

		lazy val maybeInOurHand = playableIds.length == 1 &&
			state.isCritical(playableIds.head) &&
			giver != state.ourPlayerIndex &&
			receiver != state.ourPlayerIndex &&
			state.ourHand.exists(o => game.me.thoughts(o).possible.contains(playableIds.head))

		cardMatchesLastPlay || maybeInOurHand
	}

	// Can only reverse trash finesse before endgame.
	if !noConnectingPlay && (game.inEndgamePace || !validReverse) then
		return Nil

	val possibleTrash = trashWithReverse(if !game.inEndgamePace && validReverse then tfConnections.drop(beforeCount) else Nil)
	if possibleTrash.isEmpty then
		return Nil

	val symmetric = !state.deck(focus).id().forall(possibleTrash.contains) || hasSymmetricConn(game, tfConnections)

	Log.info(s"found possible trash finesse: ${state.logConns(tfConnections)} -> [${possibleTrash.fmt(state)}]${if symmetric then " (symmetric)" else ""}${if ambiguous then " (ambiguous)" else ""}")
	List(TrashFinesseFP(possibleTrash, tfConnections, orders.filter(!prev.state.deck(_).clued), symmetric = symmetric, ambiguous = ambiguous, needsBlindPlay = !validReverse))

def connectTrashFinesses(ctx: ClueContext, looksDirect: Boolean, thinksStall: FastBitSet, savePoss: Seq[FocusPossibility] = Nil, findOwn: Option[Int] = None, preferOwn: Boolean = false): List[FocusPossibility] =
	val ClueContext(prev, game, action, _) = ctx
	val (common, state) = (game.common, game.state)
	val ClueAction(giver, receiver, orders, clue) = action
	val FocusResult(focus, _, positional) = ctx.focusResult

	if game.level < Level.TrashMoves ||
		positional.contains(Positional.TrashPush) ||
		isTrashClue(prev, game, action, focus) ||
		(savePoss.nonEmpty && common.thoughts(focus).possible.intersect(state.trashSet).isEmpty)
	then
		return Nil

	val targetIds = (0 until state.variant.suits.length).toList.flatMap: suitIndex =>
		val rank = if clue.kind == ClueKind.Rank then clue.value else state.playStacks(suitIndex) + 1
		val id = Identity(suitIndex, rank)
		Option.when(
			rank <= state.maxRanks(suitIndex) &&
			state.playStacks(suitIndex) + 1 == rank &&
			state.variant.idTouched(id, clue) &&
			!savePoss.exists(_.ids.contains(id))
		)(id)

	if targetIds.isEmpty then
		return Nil

	if findOwn.isEmpty && !preferOwn then
		val bob = state.nextPlayerIndex(giver)
		val bobMatchesTarget = game.findFinesse(bob, FastBitSet.single(focus), state.heldOrders.filter(prev.provingTrash(_, giver)))
			.flatMap(state.deck(_).id())
			.exists(targetIds.contains)

		targetIds.foldLeft((List.empty[FocusPossibility], bobMatchesTarget)):
			case ((acc, skipBluff), id) =>
				val fps = connect(ctx, id, looksDirect, thinksStall, assumeTruth = skipBluff, forTrashFinesse = true)
				(acc ++ fps, skipBluff || fps.exists(_.isBluff))
		._1
	else if giver != state.ourPlayerIndex && receiver != state.ourPlayerIndex && state.deck(focus).id().exists(state.isBasicTrash) && common.thoughts(focus).possible.difference(state.trashSet).nonEmpty then
		game.findFinesse(state.ourPlayerIndex) match
			case None => Nil
			case Some(ownFinesse) =>
				val possibleBluff = !preferOwn &&
					state.nextPlayerIndex(giver) == state.ourPlayerIndex &&
					!prev.isBlindPlaying(ownFinesse) &&
					participantEmpathyPoss(game, action, focus).difference(state.trashSet.union(state.playableSet)).isEmpty

				if possibleBluff then
					val bluffableIds = common.thoughts(ownFinesse).possible.intersect(state.playableSet)
					val trashIds = common.thoughts(focus).possible.intersect(state.trashSet)
					if bluffableIds.nonEmpty then
						val conn = FinesseConn(state.ourPlayerIndex, ownFinesse, bluffableIds.toList, FinesseKind.Bluff)
						List(TrashFinesseFP(trashIds, List(conn), orders.filter(!prev.state.deck(_).clued), needsBlindPlay = true))
					else
						Nil
				else
					val unconfirmedTrash = state.heldOrders.filter(prev.provingTrash(_, giver, findOwn)).incl(focus)
					val finesseIds = game.me.thoughts(ownFinesse).inferred.filter: id =>
						targetIds.contains(id) &&
						state.isPlayable(id) &&
						!state.isInverted(id) &&
						findKnownConn(ctx, id, id, unconfirmedTrash, ConnectOpts()).isEmpty
					if finesseIds.nonEmpty then
						findTrashFinesses(ctx, List(FinesseConn(state.ourPlayerIndex, ownFinesse, finesseIds.toList, FinesseKind.True)), ambiguous = preferOwn)
					else
						Nil
	else
		Nil

/** Corrects 'possibly bluff' connections to true finesses if necessary. */
def finalizeConns(conns: List[Connection], givenByUs: Boolean = false) =
	if conns.isEmpty then conns else
		val newHead = conns.head match
			case f: FinesseConn if f.possiblyBluff =>
				if conns.count(_.isInstanceOf[FinesseConn]) > 1 then
					Log.info("rewriting to true finesse")
					f.copy(fKind = FinesseKind.True)
				else if givenByUs then
					f.copy(fKind = FinesseKind.Bluff)
				else
					f

			case x => x

		newHead +: conns.tail
