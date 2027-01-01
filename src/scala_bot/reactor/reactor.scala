package scala_bot.reactor

import cats.effect.IO

import scala_bot.basics._
import scala_bot.endgame.EndgameSolver
import scala_bot.lib.{FastBitSet, Frac}
import scala_bot.logger._
import scala_bot.utils._

case class ReactorWC(
	giver: Int,
	reacter: Int,
	receiver: Int,
	receiverHand: Vector[Int],
	clue: BaseClue,
	focusSlot: Int,
	inverted: Boolean,
	turn: Int
)

case class Reactor(
	tableID: Int,
	state: State,
	players: Vector[Player],
	common: Player,
	base: (State, Vector[ConvData], Vector[Player], Player),
	lastActions: Vector[Option[Action]],

	waiting: Option[ReactorWC] = None,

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

	zcsTurns: Vector[Option[Int]]
) extends Game:
	val goodTouch = false

	override def filterPlayables(player: Player, playerIndex: Int, orders: Seq[Int], assume: Boolean = true) =
		// if orders.nonEmpty then
		// 	Log.info(s"$orders ${orders.map(player.thoughts(_).id(infer = true))} ${orders.map(meta(_).signalTurn)}")

		orders.filterNot: o =>
			val linked = meta(o).signalTurn.isEmpty &&
				player.links.exists(l => l.getOrders.contains(o) && l.getOrders.max != o)

			// Drag direction not known
			val invertedNotKnown = state.variant.inverted &&
				meta(o).status != CardStatus.CalledToDiscard &&
				meta(o).status != CardStatus.CalledToPlay &&
				meta(o).status != CardStatus.DragToPlay &&
				player.thoughts(o).possibilities.exists(state.isInverted) &&
				player.thoughts(o).possibilities.exists(!state.isInverted(_))

			linked ||
			invertedNotKnown ||
			orders.exists: o2 =>
				o2 != o &&
				// o2 was queued earlier
				meta(o2).signalTurn.exists(t2 => meta(o).signalTurn.exists(_ > t2)) &&
				{
					player.thoughts(o).id(infer = true) match
						case Some(id) =>
							player.thoughts(o2).matches(id, infer = true)
						case None =>
							// o2 could connect before o
							player.thoughts(o2).inferred.exists: id =>
								id.next.exists(player.thoughts(o).inferred.contains)
				}

	override def validArr(id: Identity, order: Int): Boolean =
		val infoLock = this.me.thoughts(order).infoLock
		!infoLock.isDefined || infoLock.get.contains(id)

	override inline def inEndgamePace: Boolean =
		state.pace < state.numPlayers - 1

	def chop(playerIndex: Int) =
		state.hands(playerIndex).find:
			meta(_).status == CardStatus.CalledToDiscard
		.orElse:
			state.hands(playerIndex).find: order =>
				zcsTurns(playerIndex).forall(_ >= state.deck(order).turnDrawn) &&
				!state.deck(order).clued &&
				(meta(order).status == CardStatus.None || meta(order).status == CardStatus.PermissionToDiscard)

	def mustClue: Boolean =
		if !state.canClue then false else
			val playerIndex = state.currentPlayerIndex
			val zelda = state.lastPlayerIndex(playerIndex)
			val bob = state.nextPlayerIndex(playerIndex)
			val bobChop = chop(bob)
			val bobChopId = bobChop.flatMap(state.deck(_).id())

			lazy val knownDupe = bobChopId.exists: id =>
				state.hands(bob).exists: o =>
					!bobChop.contains(o) &&
					players(zelda).thoughts(o).matches(id) &&
					this.me.thoughts(o).matches(id)

			lazy val unknownPlay = lastActions(zelda).existsM:
				case PlayAction(_, order, id) =>
					id.exists: i =>
						bobChopId.contains(i) &&
						common.thoughts(order).oldInferred.get != IdentitySet.single(i)

			if common.obviousLoaded(this, bob) then
				false
			else if bobChopId.exists(i => state.isCritical(i) && !(state.isPlayable(i) && state.isInverted(i))) then
				true
			else if bobChopId.exists(state.isBasicTrash) then
				unknownPlay
			else if knownDupe then
				false
			else if bobChopId.exists(i => (state.isPlayable(i) && !state.isInverted(i)) || (i.rank == 2 && !(state.isPlayable(i) && state.isInverted(i)))) then
				true
			else
				false

	def reinterpPlay(prev: Reactor, action: PlayAction | DiscardAction): Option[Reactor] =
		val (order, id) = action match
			case PlayAction(playerIndex, order, id) => (order, id)
			case DiscardAction(playerIndex, order, id, _) => (order, id)

		if id.isEmpty then
			return None

		val needsReplay =
			action.playerIndex == state.ourPlayerIndex &&
			prev.me.thoughts(order).possible.length > 1 &&
			prev.meta(order).status == CardStatus.GentlemansDiscard &&
			future(order).length > 1

		Option.when(needsReplay) {
			copy(
				future = future.updated(order, IdentitySet.single(id.get))
			)
			.replay(state.deck(order).turnDrawn)
			.toOption
		}.flatten

object Reactor:
	private def init(
		tableID: Int,
		state: State,
		inProgress: Boolean,
		t: (players: Vector[Player], common: Player)
	): Reactor =
		Reactor(
			tableID = tableID,
			state = state,
			players = t.players,
			common = t.common,
			base = (state, Vector(), t.players, t.common),
			deckIds = Vector.fill(state.variant.totalCards)(None),
			future = Vector.fill(state.variant.totalCards)(state.allIds),
			lastActions = Vector.fill(state.numPlayers)(None),
			inProgress = inProgress,
			zcsTurns = Vector.fill(state.numPlayers)(None)
		)

	def apply(tableID: Int, state: State, inProgress: Boolean) =
		init(tableID, state, inProgress, genPlayers(state))

	private def checkMissed(game: Reactor, playerIndex: Int, actionOrder: Int) =
		game.state.hands(playerIndex)
			.find(o => game.meta(o).urgent && o != actionOrder)
			.fold(game): urgent =>
				val newCommon = game.common.withThought(urgent)(t => t.copy(
					inferred = t.oldInferred.getOrElse(throw new Exception(s"No old inferred on $urgent!")),
					oldInferred = IdentitySetOpt.empty,
					infoLock = IdentitySetOpt.empty
				))
				val newMeta = game.meta.updated(urgent,
					game.meta(urgent).cleared.reason(game.state.turnCount))

				game.copy(common = newCommon, meta = newMeta)

	given GameOps[Reactor] with
		def copyWith(game: Reactor, updates: GameUpdates) =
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

		def withThought(game: Reactor, order: Int)(f: Thought => Thought) =
			game.copy(common = game.common.withThought(order)(f))

		def withState(game: Reactor)(f: State => State) =
			game.copy(state = f(game.state))

		def withId(game: Reactor, order: Int, id: Identity) =
			val deck = game.state.deck

			game.copy(
				state = game.state.copy(deck =
					deck.updated(order, deck(order).copy(identity = Some(id)))
				),
				deckIds = game.deckIds.updated(order, Some(id))
			)

		def blank(game: Reactor, keepDeck: Boolean) =
			Reactor(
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
				zcsTurns = Vector.fill(game.state.numPlayers)(None)
			)

		def interpretClue(prev: Reactor, game: Reactor, action: ClueAction): Reactor =
			val state = game.state
			val ClueAction(giver, receiver, orders, _) = action

			val interpretedGame = checkMissed(game.elim(), giver, 99)
				.when(_.waiting.exists(_.reacter == giver)):
					_.copy(waiting = None)
				.pipe: g =>
					val (interp, interpGame) = g.nextInterp match
						case _ if g.state.variant.emptyClues && orders.isEmpty =>
							Log.highlight(Console.YELLOW, "empty clue!")
							(ClueInterp.Useless, g)

						case Some(interp) =>
							Log.info(s"forcing rewinded interp $interp!")
							if interp == ClueInterp.Reactive then
								val reacter = state.nextPlayerIndex(giver)
								interpretReactive(prev, g, action, reacter, looksStable = true)
							else
								interpretStable(prev, g, action, stall = false)

						case None if prev.common.obviousLocked(prev, giver) || game.inEndgamePace || (prev.state.clueTokens == 8 && prev.common.obviousPlayables(game, giver).isEmpty) =>
							interpretStable(prev, g, action, stall = true)

						case None =>
							val reacter = (1 until state.numPlayers).findSome: i =>
								val playerIndex = (giver + i) % state.numPlayers

								// The clue may reveal a new playable, or the clue may fix a bad-touched card that looked playable previously
								val oldPlayables = prev.common.obviousPlayables(prev, playerIndex)
								val newPlayables = g.common.obviousPlayables(g, playerIndex)
								val playables = oldPlayables.filter(newPlayables.contains)

								if playables.isEmpty then
									Log.info(s"reacter is ${state.names(playerIndex)}")
									Some(playerIndex)
								else
									Log.info(s"${state.names(playerIndex)} has playables $playables, not reacter")
									None

							val fixed = checkFix(prev, g, action) match
								case FixResult.Normal(cluedResets, duplicateReveals) =>
									cluedResets ++ duplicateReveals
								case _ => Nil
							val allowableFix = receiver == state.nextPlayerIndex(giver) && fixed.nonEmpty

							reacter match
								case None => (if allowableFix then ClueInterp.Fix else ClueInterp.Mistake, g)

								case Some(reacter) if reacter == receiver =>
									interpretStable(prev, g, action, stall = false)

								case Some(reacter) =>
									val prevPlayables = prev.players(receiver).obviousPlayables(prev, receiver)

									// Urgent fix on previous playable
									if allowableFix && fixed.exists(prevPlayables.contains) then
										(ClueInterp.Fix, g)
									else
										interpretReactive(prev, g, action, reacter, looksStable = false)

					if interp == ClueInterp.Mistake then
						Log.warn("interpreted mistake!")

					interpGame.withMove(interp)

			val signalledPlays = interpretedGame.state.heldOrders.filter: o =>
				interpretedGame.gainedStatus(prev, o, CardStatus.DragToPlay) ||
				interpretedGame.gainedStatus(prev, o, CardStatus.CalledToPlay)

			val eliminatedGame = interpretedGame.elim()
			val playsAfterElim = eliminatedGame.state.heldOrders.filter: o =>
				eliminatedGame.meta(o).status == CardStatus.DragToPlay ||
				eliminatedGame.meta(o).status == CardStatus.CalledToPlay

			eliminatedGame
				.pipe: g =>
					if playsAfterElim.size < signalledPlays.size then
						Log.warn(s"lost play signal on ${signalledPlays.filter(!playsAfterElim.contains(_))} after elim!")
						g.withMove(ClueInterp.Mistake, overwrite = true)
					else if unacceptableClue(prev, g, action) then
						g.withMove(ClueInterp.Mistake, overwrite = true)
					else
						g
				.when(!_.state.canClue): g =>
					g.copy(zcsTurns =
						(0 until g.state.numPlayers).foldLeft(g.zcsTurns): (acc, i) =>
							if acc(i).isDefined then acc else
								acc.updated(i, Some(state.turnCount))
					)
				.copy(nextInterp = None)

		def interpretDiscard(prev: Reactor, game: Reactor, action: DiscardAction): Reactor =
			val state = game.state
			val DiscardAction(playerIndex, order, id, failed) = action

			checkMissed(game, playerIndex, order)
				.when(_ => failed): g =>
					Log.warn("bombed! clearing waiting")

					// val initial = (g.common, g.meta)
					// val (clearedC, clearedM) = state.heldOrders.foldLeft(initial) { case ((c, m), order) =>
					// 	val newC = c.withThought(order)(t => t.copy(
					// 		inferred = t.possible,
					// 		oldInferred = IdentitySetOpt.empty,
					// 		infoLock = IdentitySetOpt.empty,
					// 	))
					// 	val newM = m.updated(order, m(order).cleared)
					// 	(newC, newM)
					// }
					g.copy(
						waiting = None
						// common = clearedC,
						// meta = clearedM
					)
				.pipe: g =>
					lazy val usefulDc = !failed && prev.state.deck(order).clued &&
						id.exists(state.isUseful) &&
						prev.meta(order).status != CardStatus.CalledToDiscard &&
						!(prev.common.thinksLocked(prev, playerIndex) && prev.state.clueTokens == 0)

					g.waiting match
						case Some(wc) =>
							if id.exists(i => state.variant.suits(i.suitIndex).inverted) then
								reactPlay(prev, g, playerIndex, order, wc)
							else
								reactDiscard(prev, g, playerIndex, order, wc)

						case None if usefulDc  =>
							interpretUsefulDc(g, action) match
								case DiscardResult.None =>
									g.withMove(DiscardInterp.None)

								case DiscardResult.Mistake =>
									g.withMove(DiscardInterp.Mistake)

								case DiscardResult.GentlemansDiscard(targets, _) =>
									targets.foldLeft((g, state)):
										case ((acc, hypoState), o) =>
											val hidden = o != targets.last
											val inferred = if hidden then hypoState.playableSet else IdentitySet.single(id.get)
											val newState = g.me.thoughts(o).id().fold(hypoState): i =>
												hypoState.withPlay(i)

											acc.copy(
												common = acc.common.withThought(o)(_.copy(inferred = inferred)),
												meta = acc.meta.updated(o, g.meta(o).copy(
													status = CardStatus.GentlemansDiscard,
													hidden = hidden
												))
											) -> newState
									._1
									.withMove(DiscardInterp.GentlemansDiscard)

								case DiscardResult.Sarcastic(orders) =>
									g.copy(common = g.common.copy(links = Link.Sarcastic(FastBitSet.from(orders), id.get) +: g.common.links))
										.withMove(DiscardInterp.Sarcastic)

								case DiscardResult.Baton(_, _) =>
									throw new Error("baton unsupported!")
						case None =>
							g.withMove(DiscardInterp.None).pipe: g2 =>
								val resetCtd =
									prev.state.hands(playerIndex)(0) == order &&
									!prev.isTouched(order) &&
									prev.chop(playerIndex).exists(o => o < order && g2.meta(o).status == CardStatus.CalledToDiscard)

								if !resetCtd then g2 else
									Log.highlight(Console.CYAN, s"${state.names(playerIndex)} discarded slot 1 while having ctd, removing!")
									g2.withMeta(prev.chop(playerIndex).get)(_.copy(status = CardStatus.None))
				.elim()

		def interpretPlay(prev: Reactor, game: Reactor, action: PlayAction): Reactor =
			val PlayAction(playerIndex, order, id) = action

			game.reinterpPlay(prev, action).getOrElse:
				checkMissed(game, playerIndex, order)
					.pipe: g =>
						g.waiting match
							case Some(wc) =>
								if id.exists(i => game.state.variant.suits(i.suitIndex).inverted) then
									reactDiscard(prev, g, playerIndex, order, wc)
								else
									reactPlay(prev, g, playerIndex, order, wc)
							case None => g.withMove(PlayInterp.None)
					.elim()

		def updateTurn(game: Reactor, action: TurnAction): Reactor =
			val currentPlayerIndex = action.currentPlayerIndex
			val state = game.state

			if currentPlayerIndex == -1 then
				game
			else
				val nextQueuedPlayable =
					state.hands(currentPlayerIndex).filter: o =>
						(game.meta(o).status == CardStatus.CalledToPlay || game.meta(o).status == CardStatus.DragToPlay) &&
						!game.knownInverted(o) &&
						game.common.thoughts(o).id(infer = true).isEmpty
					.minByOption: o =>
						game.meta(o).signalTurn

				game.when(_.waiting.exists(_.reacter == state.lastPlayerIndex(currentPlayerIndex))): g =>
					g.copy(waiting = None)
				.when(_ => nextQueuedPlayable.isDefined): g =>
						val order = nextQueuedPlayable.get
						val newInferred = g.common.thoughts(order).inferred.intersect(state.playableSet)

						if newInferred.isEmpty then
							val newCommon = g.common.withThought(order)(_.resetInferences())
							val newMeta = g.meta.updated(order, g.meta(order).copy(
								status = CardStatus.None,
								by = None,
								trash = true
							))
							g.copy(common = newCommon, meta = newMeta)
						else
							g.copy(common = game.common.withThought(order)(_.copy(inferred = newInferred)))
				.when(g => !g.common.thinksLoaded(g, currentPlayerIndex)): g =>
					g.chop(currentPlayerIndex).fold(g): chop =>
						val hasPtd =
							(state.clueTokens > 1 || (state.clueTokens == 1 && !g.justGainedClue(currentPlayerIndex))) &&
							g.meta(chop).status != CardStatus.PermissionToDiscard &&
							!g.common.thinksLocked(g, currentPlayerIndex) &&
							!g.mustClue

						if hasPtd then
							Log.info(s"writing ptd on ${state.names(currentPlayerIndex)}")
							g.withMeta(chop)(_.copy(status = CardStatus.PermissionToDiscard))
						else
							g
				.when(g => g.state.canClue && g.zcsTurns.exists(_.isDefined)): g =>
					// current player has a clue, so everyone else loses zcs
					g.copy(zcsTurns =
						(0 until state.numPlayers).foldLeft(g.zcsTurns): (acc, i) =>
							if i == currentPlayerIndex then acc else
								acc.updated(i, None)
					)
				.elim()

		def takeAction(game: Reactor): IO[PerformAction] =
			val (state, me) = (game.state, game.me)
			val nextPlayerIndex = state.nextPlayerIndex(state.ourPlayerIndex)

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

			lazy val urgentAction = state.ourHand.find(game.meta(_).urgent).flatMap: urgent =>
				Log.info(s"urgent $urgent")
				val urgentBobSave =
					state.canClue &&
					game.waiting.exists: wc =>
						wc.reacter == state.ourPlayerIndex && wc.receiver != nextPlayerIndex
					&&
					!game.common.obviousLoaded(game, nextPlayerIndex) &&
					game.chop(nextPlayerIndex).exists: o =>
						state.deck(o).id().exists: id =>
							state.isCritical(id) &&
							!(state.isInverted(o) && state.isPlayable(id))

				if urgentBobSave then
					Log.warn("ignoring urgent play/discard to save bob!")

					val level = Logger.level
					Logger.setLevel(LogLevel.Off)

					val bobClues = if !state.canClue then Nil else
						state.allValidClues(nextPlayerIndex).map: clue =>
							val perform = PerformAction.fromClue(clue)
							val action = perform.toAction(state, state.ourPlayerIndex)
							(perform, action)

					val bestClue = bobClues.maxBy((_, action) => evalAction(game, action))._1

					Logger.setLevel(level)
					Some(bestClue)
				else
					game.meta(urgent).status match
						case CardStatus.CalledToPlay | CardStatus.DragToPlay if me.thoughts(urgent).possible.difference(state.trashSet).nonEmpty =>
							Some(PerformAction.Play(urgent))
						case CardStatus.CalledToDiscard if me.thoughts(urgent).possible.difference(state.criticalSet).nonEmpty =>
							Some(PerformAction.Discard(urgent))
						case _ =>
							Log.warn(s"unexpected urgent card status: ${game.meta(urgent).status}")
							None

			lazy val normalAction =
				val playableOrders =
					val commonP = game.common.obviousPlayables(game, state.ourPlayerIndex)
					val knownP = me.obviousPlayables(game, state.ourPlayerIndex)

					// If there is are commonly known playables that might connect to the reacter,
					// we must play the oldest one.
					val possibleConnectors =
						if commonP.nonEmpty && game.waiting.exists(_.receiver == state.ourPlayerIndex) then
							val reacter = game.waiting.get.reacter
							commonP.filter: p =>
								me.thoughts(p).inferred.exists:
									_.next.exists: id =>
										state.hands(reacter).exists: o =>
											me.thoughts(o).matches(id)
						else Nil

					if possibleConnectors.nonEmpty then
						Log.highlight(Console.CYAN, s"restricting playables to $possibleConnectors, since reverse reacter might need to connect")
						Vector(possibleConnectors.minBy(game.meta(_).signalTurn.getOrElse(99)))

					else if knownP.nonEmpty then
						// Don't play if there is a focused card that looks exactly like this one (no OCM in reactor)
						knownP.filter: order =>
							game.meta(order).status == CardStatus.CalledToPlay ||
							game.meta(order).status == CardStatus.DragToPlay ||
							game.meta(order).status == CardStatus.GentlemansDiscard ||
							!state.hands(state.ourPlayerIndex).exists: o =>
								o != order && me.thoughts(o).possible == me.thoughts(order).possible && game.meta(o).focused
					else
						me.thinksPlayables(game, state.ourPlayerIndex)

				Log.info(s"playables $playableOrders")

				val canClue = state.canClue && !game.waiting.exists(_.receiver == state.ourPlayerIndex)

				val allClues = if !canClue then Nil else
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

				// We have a play and the reacter might play on top of us
				lazy val potentialForcedPlay = allPlays.nonEmpty &&
					game.waiting.exists(_.reacter == nextPlayerIndex) &&
					playableOrders.exists:
						game.me.thoughts(_).inferred.exists: id =>
							state.hands(nextPlayerIndex).exists: o =>
								id.next.contains(state.deck(o).id().get)

				val cantDiscard = state.clueTokens == 8 ||
					(state.pace == 0 && (allClues.nonEmpty || allPlays.nonEmpty)) ||
					potentialForcedPlay
				Log.info(s"can discard: ${!cantDiscard} ${state.clueTokens}")

				val allDiscards: Seq[(PerformAction, Action)] = if cantDiscard then Nil else
					val trash = me.thinksTrash(game, state.ourPlayerIndex)

					val expectedDiscards =
						if trash.nonEmpty then
							trash
						else if !me.obviousLocked(game, state.ourPlayerIndex) && allPlays.isEmpty && !game.mustClue then
							game.chop(state.ourPlayerIndex).toVector
						else
							Vector.empty

					val discardOrders =
						// Someone needs to react to our hand: don't do anything weird
						if game.waiting.exists(_.receiver == state.ourPlayerIndex) then
							expectedDiscards
						else
							(expectedDiscards ++ me.discardable(game, state.ourPlayerIndex)).distinct

					Log.info(s"discardable $discardOrders $expectedDiscards")
					discardOrders.map: o =>
						val action = DiscardAction(state.ourPlayerIndex, o, me.thoughts(o).id(infer = true))
						(PerformAction.tryDiscard(game, o), action)

				val allActions = allClues.concat(allPlays).concat(allDiscards)

				if allActions.isEmpty then
					if state.clueTokens == 8 then
						Log.error("no actions available at 8 clues! Playing slot 1")
						PerformAction.Play(state.ourHand.head)
					else
						PerformAction.tryDiscard(game, me.lockedDiscard(state, state.ourPlayerIndex))
				else
					allActions.maxBy((_, action) => evalAction(game, action))._1

			solveEndgame.flatMap: solved =>
				solved.map(IO.pure).getOrElse:
					IO(urgentAction.getOrElse(normalAction))

		def findAllClues(game: Reactor, giver: Int) =
			val state = game.state
			val level = Logger.level
			Logger.setLevel(LogLevel.Off)

			def clueValue(clue: Clue): Double =
				val orders = state.clueTouched(state.hands(clue.receiver), clue)
				val action = ClueAction(giver, clue.receiver, orders, clue.base)

				// Only touches previously-clued trash
				if orders.forall(o => state.deck(o).clued && state.isBasicTrash(state.deck(o).id().get)) then
					return -99

				Log.highlight(Console.GREEN, s"===== Predicting value for ${clue.fmt(state)} =====")
				val hypoGame = game.simulateClue(action, log = true)

				if hypoGame.lastMove == Some(ClueInterp.Mistake) then
					return -100

				getResult(game, hypoGame, action)

			val allClues =
				(for
					receiver <- (0 until state.numPlayers) if receiver != giver
					clue   <- state.allValidClues(receiver)
					value = clueValue(clue)
				yield
					(clue, value))
				.span((_, value) => value > -1)
				.pipe: (useful, notUseful) =>
					notUseful.maxByOption((_, value) => value).fold(useful): bestUseless =>
						useful :+ bestUseless
				.sortBy((_, value) => -value)
				// .pipe: clues =>
				// 	for (clue, value) <- clues do
				// 		Log.info(s"clue ${clue.fmt(state)} $value")
				// 	clues
				.map((clue, _) => PerformAction.fromClue(clue))

			Logger.setLevel(level)
			allClues

		def findAllDiscards(game: Reactor, playerIndex: Int): List[PerformAction] =
			val trash = game.common.thinksTrash(game, playerIndex)
			val expectedDiscards = if trash.nonEmpty then trash else game.chop(playerIndex).toVector

			val target = expectedDiscards.headOption.getOrElse:
				game.players(playerIndex).lockedDiscard(game.state, playerIndex)

			List(PerformAction.Discard(target))

		def findAllPlays(game: Reactor, playerIndex: Int, infer: Boolean = false) =
			val playables =
				if infer || game.state.endgameTurns.isDefined then
					game.players(playerIndex).thinksPlayables(game, playerIndex, excludeTrash = true)
				else
					game.players(playerIndex).obviousPlayables(game, playerIndex)

			val level = Logger.level
			Logger.setLevel(LogLevel.Off)

			val allPlays = playables.flatMap: order =>
				val action = PlayAction(playerIndex, order)
				val valid =
					game.waiting.isEmpty || {
						Log.highlight(Console.GREEN, s"===== Predicting value for ${action.fmt(game.state)} =====")
						val hypoGame = game.simulate(action)
						hypoGame.lastMove != Some(PlayInterp.Mistake)
					}

				Option.when(valid):
					PerformAction.tryPlay(game, order)

			Logger.setLevel(level)
			allPlays

		def evalAction(game: Reactor, action: Action): Double =
			_evalAction(game, action)

		override def preferEndgameClue(game: Reactor): Boolean =
			val state = game.state
			val nextPlayerIndex = state.nextPlayerIndex(state.ourPlayerIndex)

			!game.players(nextPlayerIndex).thinksLoaded(game, nextPlayerIndex) &&
			game.chop(nextPlayerIndex).exists: o =>
				state.deck(o).id().exists(state.isCritical)
