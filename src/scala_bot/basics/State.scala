package scala_bot.basics

import scala_bot.lib.FastBitSet
import scala_bot.utils._
import scala.util.matching.Regex

case class State(
	turnCount: Int = 0,
	clueTokens: Int = 8,
	halfClueToken: Boolean = false,
	strikes: Int = 0,
	endgameTurns: Option[Int] = None,
	nextCardOrder: Int = 0,
	cardsLeft: Int,

	playStacks: Vector[Int],
	discardStacks: Vector[Vector[Vector[Int]]],
	maxRanks: Vector[Int],
	baseCount: Vector[Int],

	variant: Variant,
	playableSet: IdentitySet,
	criticalSet: IdentitySet,
	trashSet: IdentitySet,
	cardCount: Array[Int],

	numPlayers: Int,
	names: Vector[String],
	hands: Vector[Vector[Int]],
	deck: Vector[Card],
	holderOf: Vector[Int],
	heldOrders: FastBitSet,

	ourPlayerIndex: Int,
	actionList: Vector[List[Action]] = Vector(),
	numPlayerActions: Int = 0,
	currentPlayerIndex: Int = 0
):
	inline def allIds = variant.allIds

	def withDiscard(id: Identity, order: Int) =
		val Identity(suitIndex, rank) = id
		val ord = id.toOrd
		val newStacks = discardStacks.updated(suitIndex,
			discardStacks(suitIndex).updated(rank - 1, order +: discardStacks(suitIndex)(rank - 1)))

		val newBase = baseCount.updated(ord, baseCount(ord) + 1)

		val (newMax, newCritical, newTrash, newPlayable) =
			if isBasicTrash(id) then
				(maxRanks, criticalSet, trashSet, playableSet)
			else if newStacks(suitIndex)(rank - 1).length == cardCount(ord) then
				val newTrash = (rank to maxRanks(suitIndex)).foldLeft(trashSet): (acc, rank) =>
					acc.union(Identity(suitIndex, rank))

				(maxRanks.updated(suitIndex, math.min(maxRanks(suitIndex), rank - 1)),
				criticalSet.difference(newTrash),
				newTrash,
				playableSet.difference(id))
			else
				val critical = cardCount(ord) - newBase(ord) == 1
				(maxRanks,
				if critical then criticalSet.union(id) else criticalSet,
				trashSet,
				playableSet)

		copy(
			discardStacks = newStacks,
			baseCount = newBase,
			maxRanks = newMax,
			playableSet = newPlayable,
			criticalSet = newCritical,
			trashSet = newTrash
		)

	def withPlay(id: Identity) =
		val newPlayable = id.next match
			case Some(next) if maxRanks(next.suitIndex) >= next.rank => playableSet.difference(id).union(next)
			case _ => playableSet.difference(id)

		copy(
			playStacks = playStacks.updated(id.suitIndex, id.rank),
			baseCount = baseCount.updated(id.toOrd, baseCount(id.toOrd) + 1),
			playableSet = newPlayable,
			trashSet = trashSet.union(id)
		).when(_ => id.rank == 5)(_.regainClue)

	/** Returns an updated state after trying to insert the action on the specified turn.
	  * Does nothing if that turn already contains the action.
	  *
	  * @param actionList The existing list of actions.
	  * @param action The action to insert.
	  * @throws IndexOutOfBoundsException If the action list is too short for the turn provided.
	  */
	def addAction(action: Action) =
		if turnCount < actionList.size then
			if actionList(turnCount).contains(action) then
				// Log.error(s"Action $action already exists in turn $turn")
				this
			else
				copy(
					actionList = actionList.updated(turnCount, actionList(turnCount) :+ action),
					numPlayerActions = numPlayerActions + (if action.isPlayerAction then 1 else 0)
				)
		else if turnCount == actionList.size then
			copy(
				actionList = actionList :+ List(action),
				numPlayerActions = numPlayerActions + (if action.isPlayerAction then 1 else 0)
			)
		else
			throw new IndexOutOfBoundsException(s"Attempted to add action to turn $turnCount, but action list had size ${actionList.size}")

	def tryPlay(id: Identity) =
		if isPlayable(id) then withPlay(id) else this

	def regainClue =
		if variant.clueStarved then
			if halfClueToken then
				copy(clueTokens = clueTokens + 1, halfClueToken = false)
			else
				copy(halfClueToken = clueTokens < 8)
		else
			copy(clueTokens = 8.min(clueTokens + 1))

	inline def ended =
		strikes == 3 || score == maxScore || (endgameTurns.isDefined && endgameTurns.get == 0)

	inline def score = playStacks.fastSum
	inline def maxScore = maxRanks.fastSum

	/** The remaining score that can be achieved. */
	inline def remScore = maxScore - score

	inline def pace = score + cardsLeft + numPlayers - maxScore

	inline def lastPlayerIndex(playerIndex: Int) =
		(playerIndex + numPlayers - 1) % numPlayers

	inline def nextPlayerIndex(playerIndex: Int) =
		(playerIndex + 1) % numPlayers

	inline def isBasicTrash(id: Identity) =
		trashSet.contains(id)

	inline def isUseful(id: Identity) =
		!trashSet.contains(id)

	def playableAway(id: Identity) =
		id.rank - (playStacks(id.suitIndex) + 1)

	inline def isPlayable(id: Identity) = playableSet.contains(id)

	inline def isCritical(id: Identity) =
		criticalSet.contains(id)

	inline def ourHand = hands(ourPlayerIndex)

	def clueTouched(orders: Seq[Int], clue: ClueLike) =
		orders.filter(order => variant.cardTouched(deck(order), clue))

	def allColourClues(receiver: Int) =
		for
			suitIndex <- (0 until variant.colourableSuits.length).view
			clue = Clue(ClueKind.Colour, suitIndex, receiver) if clueTouched(hands(receiver), clue).nonEmpty
		yield
			clue

	def allValidClues(receiver: Int) =
		val rankClues =
			for
				rank <- (1 to 5).view if !variant.rankMods(rank).exists(v =>
					v == VarMod.Pinkish || v == VarMod.Brownish || v == VarMod.Deceptive)
			yield
				Clue(ClueKind.Rank, rank, receiver)

		val colourClues =
			for
				suitIndex <- (0 until variant.colourableSuits.length).view
			yield
				Clue(ClueKind.Colour, suitIndex, receiver)

		rankClues.concat(colourClues).filter: clue =>
			clueTouched(hands(receiver), clue.base).nonEmpty

	def hasConsistentInfs(thought: Thought, me: Player) =
		thought.possible.length == 1 || {
			deck(thought.order).id() match
				case Some(id) => thought.inferred.contains(id)
				case None => thought.inferred.intersect(me.thoughts(thought.order).possible).nonEmpty
		}

	def canClue = clueTokens > 0

	/**
	 * Returns whether a suit exists with the given regex.
	 * Regex is slow, so prefer using e.g. this.variant.pinkish over includesVariant(PINKISH).
	 */
	def includesVariant(regex: Regex) =
		variant.suits.exists(suit => regex.matches(suit.name))

	def multiplicity(ids: IdentitySet) =
		var count = 0
		ids.foreach: id =>
			count += cardCount(id.toOrd)

		count

	def inStartingHand(order: Int)=
		order < numPlayers * HAND_SIZE(numPlayers)

	def expandShort(short: String) =
		if short.length != 2 then
			throw new IllegalArgumentException(s"Short should be exactly 2 characters! (eg. r5)")

		val suitIndex = variant.suits.indexWhere(_.abbreviation == short.charAt(0))
		if suitIndex == -1 then
			throw new IllegalArgumentException(s"Colour $short doesn't exist in selected variant!")

		if !short.charAt(1).isDigit then
			throw new IllegalArgumentException(s"Rank $short doesn't exist in selected variant!")

		Identity(suitIndex, short.charAt(1) - '0')

	def logId(id: Identity) =
		s"${variant.suits(id.suitIndex).abbreviation}${id.rank}"

	def logId(id: Option[Identity]): String =
		id match
			case Some(id) => logId(id)
			case None => "xx"

	def logId(id: Identifiable): String =
		logId(id.id())

	def logId(order: Int): String =
		logId(deck(order).id())

	def logConn(conn: Connection) =
		val ids = conn.ids
		val idStr = if ids.length == 1 then logId(ids.head) else s"[${ids.map(logId).mkString(",")}]"
		val extra = conn match
			case p: PlayableConn => if p.insertingInto.isDefined then " (inserted)" else ""
			case f: FinesseConn => if f.certain then " (certain)" else if f.hidden then " (hidden)" else ""
			case _ => ""

		s"${conn.order} $idStr ${conn.kind} (${names(conn.reacting)})$extra"

	def logConns(conns: Seq[Connection]) =
		s"[${conns.map(logConn).mkString(" -> ")}]"

	def logConns(conns: Seq[Connection], nextId: Identity) =
		val terminator = if nextId.rank > 5 then "" else s" -> ${logId(nextId)}?"

		s"[${conns.map(logConn).mkString(" -> ")}$terminator]"

	def logConns(conns: Seq[Connection], nextIds: IdentitySet) =
		val terminator = if nextIds.isEmpty then "" else s" -> [${nextIds.fmt(this)}]?"

		s"[${conns.map(logConn).mkString(" -> ")}$terminator]"

	inline def isInverted(id: Identity): Boolean =
		variant.suits(id.suitIndex).inverted

	inline def isInverted(order: Int): Boolean =
		deck(order).id().exists(isInverted)

object State:
	def apply(
		names: Vector[String],
		ourPlayerIndex: Int,
		variant: Variant
	): State =
		val cardCount = Array.ofDim[Int](variant.suits.length * 5)
		var playableSet = IdentitySet.empty
		var criticalSet = IdentitySet.empty

		loop(0, _ < variant.suits.length, _ + 1): suitIndex =>
			loop(1, _ <= 5, _ + 1): rank =>
				val id = Identity(suitIndex, rank)
				val count = variant.cardCount(id)

				cardCount(id.toOrd) = count

				if rank == 1 then
					playableSet = playableSet.union(id)

				if count == 1 then
					criticalSet = criticalSet.union(id)

		State(
			cardsLeft = variant.totalCards,
			cardCount = cardCount,

			playStacks = Vector.fill(variant.suits.length)(0),
			discardStacks = Vector.fill(variant.suits.length)(Vector.fill(5)(Vector())),
			maxRanks = Vector.fill(variant.suits.length)(5),
			baseCount = Vector.fill(variant.suits.length * 5)(0),

			variant = variant,
			playableSet = playableSet,
			criticalSet = criticalSet,
			trashSet = IdentitySet.empty,
			numPlayers = names.length,

			names = names,
			hands = Vector.fill(names.length)(Vector()),
			deck = Vector.empty,
			holderOf = Vector.empty,
			heldOrders = FastBitSet.empty,

			ourPlayerIndex = ourPlayerIndex)
