package scala_bot.refSieve

import cats.effect.IO

import scala_bot.basics._
import scala_bot.endgame.EndgameSolver
import scala_bot.lib.{FastBitSet, Frac}
import scala_bot.utils._
import scala_bot.logger.{Log, Logger, LogLevel}

enum UpdateResult:
	case Remove
	case Keep

case class RefSieve(
	tableID: Int,
	state: State,
	players: Vector[Player],
	common: Player,
	base: (State, Vector[ConvData], Vector[Player], Player),
	lastActions: Vector[Option[Action]],

	meta: Vector[ConvData] = Vector(),
	deckIds: Vector[Option[Identity]],
	future: Vector[IdentitySet],
	catchup: Boolean = false,
	notes: Map[Int, Note] = Map(),
	moveHistory: Vector[Interp] = Vector.empty,
	queuedCmds: List[(String, ujson.Value)] = Nil,
	nextInterp: Option[Interp] = None,
	noRecurse: Boolean = false,
	hypothetical: Boolean = false,
	rewindDepth: Int = 0,
	inProgress: Boolean = false,

	waiting: List[WaitingConnection] = Nil,
	zcsTurn: Option[Int] = None,
	lockedShifts: Vector[Int]
) extends Game:
	val goodTouch = true

	override def loadedOnPtd = state.numPlayers == 2

	override def filterPlayables(player: Player, playerIndex: Int, orders: Seq[Int], assume: Boolean): Seq[Int] =
		orders.filter: o =>
			!player.links.exists(l => l.getOrders.contains(o) && l.getOrders.max != o) &&
			player.thoughts(o).inferred.forall(state.isPlayable) &&
			!orders.exists: o2 =>
				o != o2 &&
				player.thoughts(o).reset && !player.thoughts(o2).reset &&
				player.thoughts(o).possible == player.thoughts(o2).possible		// Look the same, but this one is reset and the other isn't

	override def validArr(id: Identity, order: Int): Boolean =
		val playables = this.me.thinksPlayables(this, state.ourPlayerIndex)
		val trash = this.me.thinksTrash(this, state.ourPlayerIndex)

		if playables.contains(order) then
			state.isPlayable(id)
		else if this.isTouched(order) && !this.common.thoughts(order).reset then
			val good = this.me.thoughts(order).possible.difference(state.trashSet)
			good.isEmpty || good.contains(id)
		else if trash.contains(order) then
			this.me.isTrash(this, id, excludeOrder = order)
		else
			true

	def chop(playerIndex: Int) =
		state.hands(playerIndex).find: o =>
			val status = meta(o).status
			status == CardStatus.CalledToDiscard ||
			status == CardStatus.PermissionToDiscard
		.orElse:
			state.hands(playerIndex).find: order =>
				zcsTurn.forall(_ >= state.deck(order).turnDrawn) &&
				!state.deck(order).clued &&
				meta(order).status == CardStatus.None

	def mustClue(playerIndex: Int) =
		val bob = state.nextPlayerIndex(playerIndex)

		state.canClue &&
		state.numPlayers > 2 &&
		!common.thinksLoaded(this, bob) &&
		chop(bob).flatMap(state.deck(_).id()).exists(id => state.isCritical(id) || state.isPlayable(id))

	def findFinesse(playerIndex: Int, connected: FastBitSet = FastBitSet.empty, ignore: FastBitSet = FastBitSet.empty) =
		val order = state.hands(playerIndex).find: o =>
			!this.isTouched(o) && !connected.contains(o)

		order.filter(!ignore.contains(_))

	def dependentConns(order: Int) =
		waiting.filter(_.connections.exists(_.order == order))

	def reinterpPlay(prev: RefSieve, action: PlayAction | DiscardAction): Option[RefSieve] =
		val (order, id) = action match
			case PlayAction(playerIndex, order, id) => (order, id)
			case DiscardAction(playerIndex, order, id, _) => (order, id)

		if id.isEmpty then
			return None

		val needsReplay =
			action.playerIndex == state.ourPlayerIndex &&
			prev.me.thoughts(order).possible.length > 1 &&
			future(order).length > 1

		Option.when(needsReplay) {
			copy(future = future.updated(order, IdentitySet.single(id.get)))
			.replay(state.deck(order).turnDrawn)
			.toOption
		}.flatten

	/** Updates the game state if the partner now has PTD. */
	def check2pPtd(prev: RefSieve, action: PlayAction | ClueAction | DiscardAction): RefSieve =
		val playerIndex = action.playerIndex
		val partner = state.nextPlayerIndex(playerIndex)

		if state.numPlayers > 2 || prev.common.thinksLocked(prev, partner) || prev.common.thinksLoaded(prev, partner) then
			return this

		val writePtd = action match
			case _: DiscardAction => true
			case _: ClueAction => prev.common.thinksLocked(prev, playerIndex)
			case p: PlayAction =>
				// Try playing the common knowledge id, if known, then see if partner becomes loaded.
				val id = prev.common.thoughts(p.order).id(infer = true)
				val hypo = id.fold(prev)(i => prev.copy(state = prev.state.withPlay(i)))

				!hypo.common.thinksLoaded(hypo, partner)

		if writePtd then
			chop(partner).fold(this): chop =>
				Log.info(s"writing ptd on ${state.names(partner)}'s chop $chop")
				this.withMeta(chop)(_.copy(status = CardStatus.PermissionToDiscard))
		else
			this

	/** Determines the unlocked card (if it exists), given a play action. */
	def unlockPromise(prev: RefSieve, action: PlayAction): Option[Int] =
		val PlayAction(playerIndex, order, id) = action

		if prev.common.thoughts(order).id(infer = true).isEmpty then
			Log.highlight(Console.CYAN, s"playing unknown card, not unlocking")
			return None

		val oldestPlay = prev.common.thinksPlayables(prev, playerIndex)
			.sortBy(o => prev.meta(o).signalTurn.getOrElse(prev.meta(o).reasoning.last))
			.headOption

		if this.common.thinksTrash(this, playerIndex).isEmpty && oldestPlay.contains(order) then
			Log.highlight(Console.CYAN, s"playing oldest/only safe playable, not unlocking")
			return None

		if id.isEmpty then
			return None

		val lockedHandR = state.hands(state.nextPlayerIndex(playerIndex)).reverse
		val knownUnlock = lockedHandR.find: o =>
			this.common.thoughts(o).matches(id.get, infer = true)

		if knownUnlock.isDefined then
			Log.highlight(Console.CYAN, s"known unlock ${knownUnlock.get}")
			return knownUnlock

		val lockedShifts = this.lockedShifts(order)

		id.get.next match
			case Some(nextId) =>
				if state.hands(playerIndex).exists(this.common.thoughts(_).matches(nextId, infer = true)) then
					Log.highlight(Console.CYAN, "unlocked player may be playing into their own hand, waiting")
					None
				else
					val (possibleMatches, nonMatches) = lockedHandR.partition: o =>
						state.deck(o).clued &&
						this.common.thoughts(o).inferred.contains(nextId)

					if lockedShifts < possibleMatches.length then
						Some(possibleMatches(lockedShifts))
					else
						nonMatches.filter(o => this.common.thoughts(o).inferred.intersect(state.playableSet).nonEmpty)
							.lift(lockedShifts - possibleMatches.length)
			case None =>
				val possiblyPlayable = lockedHandR.filter: o =>
					this.common.thoughts(o).inferred.intersect(state.playableSet).nonEmpty

				possiblyPlayable.lift(lockedShifts)

object RefSieve:
	private def init(
		tableID: Int,
		state: State,
		inProgress: Boolean,
		t: (players: Vector[Player], common: Player)
	): RefSieve =
	RefSieve(
		tableID = tableID,
		state = state,
		players = t.players,
		common = t.common,
		base = (state, Vector(), t.players, t.common),
		deckIds = Vector.fill(state.variant.totalCards)(None),
		future = Vector.fill(state.variant.totalCards)(state.allIds),
		lastActions = Vector.fill(state.numPlayers)(None),
		inProgress = inProgress,
		lockedShifts = Vector.fill(state.variant.totalCards)(0)
	)

	def apply(tableID: Int, state: State, inProgress: Boolean) =
		init(tableID, state, inProgress, genPlayers(state))

	given GameOps[RefSieve] with
		def copyWith(game: RefSieve, updates: GameUpdates) =
			game.copy(
				tableID = updates.tableID.getOrElse(game.tableID),
				state = updates.state.getOrElse(game.state),
				players = updates.players.getOrElse(game.players),
				common = updates.common.getOrElse(game.common),
				base = updates.base.getOrElse(game.base),
				meta = updates.meta.getOrElse(game.meta),
				deckIds = updates.deckIds.getOrElse(game.deckIds),
				catchup = updates.catchup.getOrElse(game.catchup),
				notes = updates.notes.getOrElse(game.notes),
				lastActions = updates.lastActions.getOrElse(game.lastActions),
				moveHistory = updates.moveHistory.getOrElse(game.moveHistory),
				queuedCmds = updates.queuedCmds.getOrElse(game.queuedCmds),
				nextInterp = updates.nextInterp.getOrElse(game.nextInterp),
				rewindDepth = updates.rewindDepth.getOrElse(game.rewindDepth),
				inProgress = updates.inProgress.getOrElse(game.inProgress),
				noRecurse = updates.noRecurse.getOrElse(game.noRecurse),
				hypothetical = updates.hypothetical.getOrElse(game.hypothetical)
			)

		def withThought(game: RefSieve, order: Int)(f: Thought => Thought) =
			game.copy(common = game.common.withThought(order)(f))

		def withState(game: RefSieve)(f: State => State) =
			game.copy(state = f(game.state))

		def withId(game: RefSieve, order: Int, id: Identity) =
			val deck = game.state.deck

			game.copy(
				state = game.state.copy(deck =
					deck.updated(order, deck(order).copy(identity = Some(id)))
				),
				deckIds = game.deckIds.updated(order, Some(id))
			)

		def blank(game: RefSieve, keepDeck: Boolean) =
			RefSieve(
				tableID = game.tableID,
				state = game.base._1,
				players = game.base._3,
				meta = game.base._2,
				common = game.base._4,
				base = game.base,
				inProgress = game.inProgress,

				deckIds = if keepDeck then game.deckIds else Vector.fill(game.state.variant.totalCards)(None),
				future = if keepDeck then game.future else Vector.fill(game.state.variant.totalCards)(game.state.allIds),
				lastActions = Vector.fill(game.state.numPlayers)(None),
				lockedShifts = Vector.fill(game.state.variant.totalCards)(0)
			)

		def interpretClue(_prev: RefSieve, _game: RefSieve, action: ClueAction): RefSieve =
			val state = _game.state
			val ClueAction(giver, receiver, orders, clue) = action
			val newlyTouched = orders.filter(!_prev.state.deck(_).clued)

			if _game.state.variant.emptyClues && orders.length == 0 then
				Log.highlight(Console.YELLOW, "empty clue!")
				return _game.withMove(ClueInterp.Useless)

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
				return interpret2pLockedClue(ctx).elim()

			val fix = checkFix(prev, game, action).isInstanceOf[FixResult.Normal]
			val trashPush = !fix && newlyTouched.forall(game.common.orderKt(game, _))

			val intent = determineFocus(ctx, push = false)

			if !fix && !trashPush then
				distributionClue(prev, game, action, intent) match
					case Some(ids) =>
						return game.withThought(intent): t =>
							t.copy(
								inferred = t.inferred.intersect(ids),
								reset = false
							)
						.withMove(ClueInterp.Distribution)
						.elim()
					case None => ()

			val prevPlayables = prev.common.thinksPlayables(prev, receiver)
			val prevLoaded = prev.common.thinksLoaded(prev, receiver)
			val stalling = prev.common.thinksLocked(prev, giver) || prev.state.clueTokens == 8

			val noInfo = state.numPlayers == 2 && !stalling && !game.inEndgamePace && orders.forall: o =>
				prev.common.thoughts(o).possible == game.common.thoughts(o).possible

			if noInfo then
				if prev.common.hypoPlays.contains(intent) && game.common.thoughts(intent).possible.intersect(state.trashSet).nonEmpty then
					val badFix = giver == state.ourPlayerIndex && !game.me.orderTrash(game, intent)

					return game.withThought(intent)(t => t.copy(inferred = t.possible.intersect(state.trashSet)))
						.withMeta(intent)(_.copy(trash = true))
						.withMove(if badFix then ClueInterp.Mistake else ClueInterp.Fix)
						.elim()

				// No-Info Double Bluff
				return (game.findFinesse(action.receiver) match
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

								game.withMeta(f1)(_.copy(status = CardStatus.DragToPlay).reason(state.turnCount).signal(state.turnCount))
									.withMeta(f2)(_.copy(status = CardStatus.DragToPlay).reason(state.turnCount).signal(state.turnCount))
									.withMove(if validNI(f1, f2) then ClueInterp.Play else ClueInterp.Mistake)
							case None =>
								game.withMeta(f1)(_.copy(status = CardStatus.DragToPlay).reason(state.turnCount).signal(state.turnCount))
									.withMeta(orders.max)(_.copy(status = CardStatus.DragToPlay).reason(state.turnCount).signal(state.turnCount))
									.withMove(if validNI(f1, orders.max) then ClueInterp.Play else ClueInterp.Mistake)
					case None =>
						game.withMove(ClueInterp.Mistake)
				).elim()

			val orangeFix = clue.kind == ClueKind.Colour &&
				state.variant.colourableSuits(clue.value).inverted &&
				orders.exists(o => prevPlayables.contains(o) && !prev.players(receiver).thinksInverted(prev.state, o))

			if orangeFix then
				Log.info(s"orange fix!")
				return game.withMove(ClueInterp.Fix)

			lazy val focus = determineFocus(ctx, push = trashPush || clue.kind == ClueKind.Colour)
			lazy val cluedGame = game.withMeta(focus)(_.copy(focused = true)).elim()

			lazy val newPlayables = cluedGame.common.thinksPlayables(cluedGame, receiver).filter(!prevPlayables.contains(_))
			lazy val loaded = cluedGame.common.thinksLoaded(cluedGame, receiver)

			val (interp, newGame) =
				if !fix && prevLoaded then
					if newlyTouched.nonEmpty then		// Loaded ref play
						if clue.kind == ClueKind.Rank && stalling then
							Log.info("rank stall!")
							(Some(ClueInterp.Stall), game)
						else if state.numPlayers == 2 && clue.kind == ClueKind.Colour then
							targetPlay(ctx, orders.max)
						else if !trashPush && clue.isEq(ClueKind.Rank, 1) then
							Log.info(s"reordering 1s!")
							(Some(ClueInterp.Reveal), game)
						else
							refPlay(ctx, right = clue.kind == ClueKind.Rank && !trashPush)

					else if stalling then
						Log.info("fill-in stall!")
						(Some(ClueInterp.Stall), game)

					else	// Loaded reclue
						targetPlay(ctx, orders.max)

				else if newlyTouched.isEmpty then
					if loaded then
						Log.info(s"revealed a safe action, not continuing")

						val newGame = newPlayables.foldLeft(game): (acc, p) =>
							acc.withMeta(p)(_.signal(state.turnCount))

						(Some(ClueInterp.Reveal), newGame)

					else if stalling then
						Log.info("fill-in stall!")
						(Some(ClueInterp.Stall), game)

					else	// Reclue
						targetPlay(ctx, orders.max)

				else if newPlayables.isEmpty && trashPush then
					Log.info(s"trash push!")
					refPlay(ctx)

				else if fix || (loaded && !(clue.kind == ClueKind.Colour && newPlayables.forall(newlyTouched.contains))) then
					if newPlayables.nonEmpty && newPlayables.forall(state.deck(_).id().exists(!state.isPlayable(_))) then
						Log.warn(s"clue makes unplayable cards $newPlayables look playable!")
						(None, game)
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

						(Some(if fix then ClueInterp.Fix else ClueInterp.Reveal), newGame)

				else if clue.kind == ClueKind.Colour then
					refPlay(ctx)

				else
					refDiscard(ctx)

			if interp.isEmpty then
				Log.warn("interpreted mistake!")

			newGame.withMove(interp.getOrElse(ClueInterp.Mistake)).elim().check2pPtd(prev, action)

		def interpretDiscard(prev: RefSieve, game: RefSieve, action: DiscardAction): RefSieve =
			val state = game.state
			val DiscardAction(playerIndex, order, id, failed) = action

			val newGame =
				if !failed && prev.state.deck(order).clued then
					val sacrifice = prev.common.thinksLocked(prev, playerIndex) ||
						(prev.common.thinksLocked(prev, state.nextPlayerIndex(playerIndex)) && prev.state.hands(playerIndex).forall(game.isSaved))

					if sacrifice then
						Log.info(s"sacrifice dc!")
						game.withMove(DiscardInterp.Sacrifice)
					else if id.exists(state.isUseful) then
						interpretUsefulDc(game, action) match
							case DiscardResult.None =>
								game.withMove(DiscardInterp.None)

							case DiscardResult.Mistake =>
								game.withMove(DiscardInterp.Mistake)

							case DiscardResult.GentlemansDiscard(targets, _) =>
								targets.foldLeft((game, game.state)):
									case ((acc, hypoState), o) =>
										val hidden = o != targets.last
										val inferred = if hidden then hypoState.playableSet else IdentitySet.single(id.get)
										val newState = game.me.thoughts(o).id().fold(hypoState): i =>
											hypoState.withPlay(i)

										acc.copy(
											common = acc.common.withThought(o)(_.copy(inferred = inferred)),
											meta = acc.meta.updated(o, game.meta(o).copy(
												status = CardStatus.GentlemansDiscard,
												hidden = hidden
											))
										) -> newState
								._1
								.withMove(DiscardInterp.GentlemansDiscard)

							case DiscardResult.Sarcastic(orders) =>
								game.copy(
									common = game.common.copy(links = Link.Sarcastic(FastBitSet.from(orders), id.get) +: game.common.links)
								)
								.withMove(DiscardInterp.Sarcastic)

							case DiscardResult.Baton(_, _) =>
								throw new Error("baton unsupported!")
					else
						game.withMove(DiscardInterp.None)
				else
					game.withMove(DiscardInterp.None)

			newGame.when(g => g.state.numPlayers == 2 && prev.state.hands(playerIndex)(0) == order && !prev.isTouched(order) && !prev.chop(playerIndex).contains(order)): g =>
				Log.highlight(Console.CYAN, s"${state.names(playerIndex)} discarded slot 1 with ptd to the right (${prev.chop(playerIndex).get}), removing ptd!")

				g.state.hands(playerIndex).foldLeft(g): (acc, o) =>
					if acc.meta(o).status != CardStatus.PermissionToDiscard then acc else
						acc.withMeta(o)(_.copy(status = CardStatus.None))
			.when(g => g.state.numPlayers == 2 && g.common.thinksLocked(g, state.nextPlayerIndex(playerIndex))): g =>
				val playables = g.common.thinksPlayables(g, playerIndex).filter(g.common.thoughts(_).id(infer = true).isDefined)

				if playables.nonEmpty then
					Log.info(s"locked shifting $playables")

				// Discarding while holding a known playable and partner is locked
				playables.foldLeft(g): (acc, o) =>
					acc.copy(lockedShifts = acc.lockedShifts.updated(o, acc.lockedShifts(o) + 1))
			.elim()
			.check2pPtd(prev, action)

		def interpretPlay(prev: RefSieve, game: RefSieve, action: PlayAction): RefSieve =
			game.reinterpPlay(prev, action).getOrElse:
				game.check2pPtd(prev, action)
					.when(g => g.state.numPlayers == 2 && g.state.pace > 2 && g.common.thinksLocked(g, g.state.nextPlayerIndex(action.playerIndex))): g =>
						// Unlock promise
						g.unlockPromise(prev, action) match
							case None =>
								Log.info(s"failed to unlock")
								val playables = g.common.thinksPlayables(g, action.playerIndex).filter(g.common.thoughts(_).id(infer = true).isDefined)

								if playables.nonEmpty then
									Log.info(s"locked shifting $playables")

								// Shift all other playables
								playables.foldLeft(g): (acc, o) =>
									acc.copy(lockedShifts = acc.lockedShifts.updated(o, acc.lockedShifts(o) + 1))
							case Some(order) =>
								g.withThought(order): t =>
									t.copy(inferred = t.inferred.intersect(g.state.playableSet))
								.tap: g =>
									Log.info(s"unlocking $order as [${g.common.strInfs(g.state, order)}]")
					.withMove(PlayInterp.None)
					.elim()

		def takeAction(game: RefSieve): IO[PerformAction] =
			val (state, me) = (game.state, game.me)

			val solveEndgame =
				if state.remScore <= state.variant.suits.length + 1 && state.pace + state.cardsLeft <= 8 then
					IO.blocking:
						Log.highlight(Console.MAGENTA, "trying to solve endgame...")

						EndgameSolver(monteCarlo = true).solve(game) match
							case Left(err) =>
								Log.info(s"couldn't solve endgame: $err")
								None
							case Right((perform, winrate, _)) =>
								if winrate < Frac(1, 100) then
									Log.info(s"winrate below 1% (${winrate.toString}), skipping")
									None
								else
									Log.info(s"endgame solved!")
									Some(perform)
				else
					IO.pure(None)

			solveEndgame.map: solved =>
				solved.getOrElse:
					val playableOrders = me.thinksPlayables(game, state.ourPlayerIndex)
					Log.info(s"playables $playableOrders")

					val allClues = if !state.canClue then Nil else
						for
							receiver <- (0 until state.numPlayers) if receiver != state.ourPlayerIndex
							clue   <- state.allValidClues(receiver)
						yield
							val perform = PerformAction.fromClue(clue)
							val action = perform.toAction(state, state.ourPlayerIndex)
							(perform, action)

					val allPlays = playableOrders.map: o =>
						val action = PlayAction(state.ourPlayerIndex, o, me.thoughts(o).id(infer = true))
						(PerformAction.tryPlay(game, o), action)

					lazy val pace0Stall = state.pace == 0 && {
						allPlays.nonEmpty || {
							allClues.nonEmpty &&
							game.state.remScore < game.state.variant.suits.length &&
							game.state.heldOrders.exists(state.deck(_).id().exists(state.isPlayable))
						}
					}

					val cantDiscard = state.clueTokens == 8 ||
						game.mustClue(state.ourPlayerIndex) ||
						pace0Stall

					Log.info(s"can discard: ${!cantDiscard}")

					val allDiscards = if cantDiscard then Nil else
						val trash = me.thinksTrash(game, state.ourPlayerIndex)
						val expectedDiscards =
							if trash.nonEmpty then
								trash
							else if (!state.canClue || allPlays.isEmpty) && !me.thinksLocked(game, state.ourPlayerIndex) then
								game.chop(state.ourPlayerIndex).toVector
							else
								Vector.empty
						val discardOrders = (expectedDiscards ++ me.discardable(game, state.ourPlayerIndex, allowLockedSacrifice = state.numPlayers == 2)).distinct

						Log.info(s"discardable $discardOrders")
						discardOrders.map: o =>
							val action = DiscardAction(state.ourPlayerIndex, o, me.thoughts(o).id(infer = true))
							(PerformAction.tryDiscard(game, o), action)

					val allActions = allClues.concat(allPlays).concat(allDiscards)

					if allActions.isEmpty then
						if state.clueTokens == 8 then
							Log.error("No actions available at 8 clues! Playing slot 1")
							PerformAction.Play(state.ourHand.head)
						else
							PerformAction.Discard(me.lockedDiscard(state, state.ourPlayerIndex))
					else
						allActions.maxBy((_, action) => evalAction(game, action))._1

		def updateTurn(game: RefSieve, action: TurnAction): RefSieve =
			val currentPlayerIndex = action.currentPlayerIndex
			val state = game.state

			val nextBlindPlay =
				(game.common.thinksPlayables(game, currentPlayerIndex) ++ state.hands(currentPlayerIndex).filter(o => game.meta(o).status == CardStatus.CalledToPlay || game.meta(o).status == CardStatus.DragToPlay))
					.filter(game.meta(_).signalTurn.isDefined)
					.minByOption(game.meta(_).signalTurn.getOrElse(99))

			nextBlindPlay.fold(game): order =>
				val newInferred = game.common.thoughts(order).inferred.intersect(state.playableSet)
				if newInferred == game.common.thoughts(order).inferred then
					game
				else
					Log.info(s"updating $order to ${newInferred.fmt(state)}")

					if newInferred.isEmpty then
						game.withThought(order)(_.resetInferences())
						.withMeta(order):
							_.copy(status = CardStatus.None, by = None, trash = true)
					else
						game.withThought(order)(_.copy(inferred = newInferred))
			.elim()

		def findAllClues(game: RefSieve, giver: Int) =
			val state = game.state

			val level = Logger.level
			Logger.setLevel(LogLevel.Off)

			var addedUselessClue = false

			def usefulFill(hypo: RefSieve, order: Int) =
				state.deck(order).clued &&
				state.isUseful(state.deck(order).id().get) &&
				hypo.common.thoughts(order).inferred.length < game.common.thoughts(order).inferred.length

			def clueBadness(clue: Clue, receiver: Int): Int =
				val orders = state.clueTouched(state.hands(receiver), clue)
				val useless = orders.forall(o => state.deck(o).clued && state.isBasicTrash(state.deck(o).id().get))

				// Clues that touch only previously-clued trash
				if useless && addedUselessClue then
					return 99

				val hypo = game.simulate(ClueAction(giver, clue.receiver, state.clueTouched(state.hands(clue.receiver), clue), clue.base))
				val legal = hypo.lastMove != Some(ClueInterp.Mistake)

				if !legal then
					return 99

				if useless then
					addedUselessClue = true

				if hypo.common.hypoScore > game.common.hypoScore then
					return -3

				// Newly-touched useful card
				else if orders.exists(o => !state.deck(o).clued && state.isUseful(state.deck(o).id().get)) then
					-2
				// Useful fill-in, or got a playable
				else if orders.exists(usefulFill(hypo, _)) || hypo.common.hypoScore > game.common.hypoScore then
					-1
				else
					0

			val allClues =
				(for
					receiver <- (0 until state.numPlayers) if receiver != giver
					clue   <- state.allValidClues(receiver)
					badness = clueBadness(clue, receiver) if badness < 99
				yield
					(clue, badness))
				.sortBy(_._2)
				.map(t => PerformAction.fromClue(t._1))

			Logger.setLevel(level)
			allClues

		def findAllDiscards(game: RefSieve, playerIndex: Int): List[PerformAction] =
			val trash = game.common.discardable(game, playerIndex)
			val target = trash.headOption
				.orElse(game.chop(playerIndex))
				.getOrElse(game.players(playerIndex).lockedDiscard(game.state, playerIndex))

			List(PerformAction.Discard(target))

		def evalAction(game: RefSieve, action: Action): Double =
			_evalAction(game, action)

		override def preferEndgameClue(game: RefSieve): Boolean =
			val state = game.state
			val nextPlayerIndex = state.nextPlayerIndex(state.ourPlayerIndex)

			!game.players(nextPlayerIndex).thinksLoaded(game, nextPlayerIndex) &&
			game.chop(nextPlayerIndex).exists: o =>
				state.deck(o).id().exists(state.isCritical)
