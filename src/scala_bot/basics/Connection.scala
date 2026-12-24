package scala_bot.basics

import scala_bot.utils._

/** Information about a particular card in a sequence of plays.
  * @define reactingDesc The index of the player holding the card.
  * @define orderDesc The position of the card in the deck (0 is the topmost card).
  */
sealed trait Connection:
	/** $reactingDesc */
	def reacting: Int
	/** $orderDesc */
	def order: Int

	/** The possible ids the card could be. */
	def ids: List[Identity]

	/** A human-readable version of the type of connection. */
	def kind: String

	/** Whether the reacting player knows this card is part of the connection (e.g. in a *Hidden Finesse*). */
	def hidden: Boolean

	def isBluff = this.matchesP:
		case f: FinesseConn => f.fKind == FinesseKind.Bluff

	def isPossiblyBluff = this.matchesP:
		case f: FinesseConn => f.fKind == FinesseKind.PossiblyBluff || f.fKind == FinesseKind.Bluff

/** A [[Connection]] where the reacting player already knew about this card before the clue.
  * @param reacting $reactingDesc
  * @param order $orderDesc
  * @param id The promised identity of the card.
  */
case class KnownConn(
	reacting: Int,
	order: Int,
	id: Identity
) extends Connection:
	def ids = List(id)
	def kind = "known"
	def hidden = false

/** A [[Connection]] where the reacting player already knew this card was playable (but not its identity) before the clue.
  * @param reacting $reactingDesc
  * @param order $orderDesc
  * @param id The promised identity of the card.
  * @param linked The orders of cards that look identical to this one. Any of these cards could be the promised identity.
  * @param insertingInto The orders of connecting cards that this is inserting in front of (i.e. in a *Layered Finesse*), if any.
  */
case class PlayableConn(
	reacting: Int,
	order: Int,
	id: Identity,
	linked: Seq[Int] = Nil,
	hidden: Boolean = false,
	/** The orders of connecting cards that this is inserting in front of (i.e. in a *Layered Finesse*), if any. */
	insertingInto: Option[Seq[Int]] = None
) extends Connection:
	def ids = List(id)
	def kind = "playable"

/** A [[Connection]] where the reacting player is prompted for this identity from the clue.
  * @param reacting $reactingDesc
  * @param order $orderDesc
  * @param id The promised identity of the card.
  */
case class PromptConn(
	reacting: Int,
	order: Int,
	id: Identity,
	hidden: Boolean = false
) extends Connection:
	def ids = List(id)
	def kind = "prompt"

enum FinesseKind:
	case True, Hidden, Certain, PossiblyBluff, Bluff

/** A [[Connection]] where the reacting player is finessed for this identity from the clue.
  * @param reacting $reactingDesc
  * @param order $orderDesc
  * @param id The promised identity of the card.
  */
case class FinesseConn(
	reacting: Int,
	order: Int,
	ids: List[Identity],
	fKind: FinesseKind,
	ambiguousPassback: Boolean = false,
	inverted: Boolean = false
) extends Connection:
	def kind =
		if fKind == FinesseKind.PossiblyBluff then "bluff?"
		else if fKind == FinesseKind.Bluff then "bluff"
		else "finesse"

	def hidden = fKind == FinesseKind.Hidden
	def possiblyBluff = fKind == FinesseKind.PossiblyBluff
	def bluff = fKind == FinesseKind.Bluff
	def certain = fKind == FinesseKind.Certain

/** A [[Connection]] where the reacting player is clued to play a specific slot without being touched.
  * @param reacting $reactingDesc
  * @param order $orderDesc
  * @param id The promised identity of the card.
  */
case class PositionalConn(
	reacting: Int,
	order: Int,
	ids: List[Identity],
	/** If possible, the targeted order and playable possibilities if the reacting player should be us instead. */
	ambiguousOwn: Option[(Int, List[Identity])]
) extends Connection:
	def kind = "positional"
	def hidden = false
/**
  * @define symmetricDesc Whether this is something the clue receiver must entertain, but is actually false.
  * @define ambiguousDesc Whether this involves us when we see another possibility not involving us.
  */
sealed trait FocusPossibility:
	def ids: IdentitySet
	def connections: List[Connection]
	/** $symmetricDesc */
	def symmetric: Boolean
	/** $ambiguousDesc */
	def ambiguous: Boolean
	/** Whether this is a save clue. */
	def save: Boolean = false

	/** Returns true if the first connection is a bluff. */
	def isBluff =
		connections.headOption.exists(_.isBluff)

	def toWC(giver: Int, receiver: Int, turn: Int, focus: Int, ambiguousSelf: Boolean = false): WaitingConnection = this match
		case f: RegularFP =>
			RegularWC(connections, giver, receiver, turn, focus, f.id, f.symmetric, ambiguousSelf = ambiguousSelf || f.complicated)
		case f: TrashFinesseFP =>
			TrashFinesseWC(connections, giver, receiver, turn, focus, f.ids, f.newlyTouched, f.symmetric, ambiguousSelf = ambiguousSelf, needsBlindPlay = f.needsBlindPlay)
		case _: SaveFP =>
			throw new Error("cannot convert save focus poss to waiting connection!")

	def withAmbiguous(ambiguous: Boolean) = this match
		case f: RegularFP      => f.copy(ambiguous = ambiguous)
		case f: SaveFP         => f
		case f: TrashFinesseFP => f.copy(ambiguous = ambiguous)

	def isBlindTrashFinesse = this.matchesP:
		case w: TrashFinesseFP => w.needsBlindPlay

case class RegularFP(
	id: Identity,
	connections: List[Connection],
	symmetric: Boolean = false,
	ambiguous: Boolean = false,
	/** Whether this requires extra plays from us (revealing a different suit than we expected). */
	complicated: Boolean = false
) extends FocusPossibility:
	def ids = IdentitySet.single(id)

case class SaveFP(
	id: Identity,
	symmetric: Boolean = false
) extends FocusPossibility:
	def ids = IdentitySet.single(id)
	def connections = Nil
	def ambiguous = false
	override def save = true

case class TrashFinesseFP(
	ids: IdentitySet,
	connections: List[Connection],
	/** The orders newly touched by the clue and thus marked trash. */
	newlyTouched: Seq[Int],
	symmetric: Boolean = false,
	ambiguous: Boolean = false,
	/** Whether the target needs to see the blind play to know their card is trash. */
	needsBlindPlay: Boolean = false
) extends FocusPossibility

/** A potential set of connections that needs more information before its truthiness can be determined.
  * @param connections   The involved connections if true.
  * @param giver         The index of the player who gave the clue.
  * @param receiver      The index of the player who received the clue.
  * @param turn          The turn the clue was given.
  * @param focus         The order of the card focused.
  * @param inferences    The identities of the focused card if true.
  * @param symmetric     $symmetricDesc
  * @param ambiguousSelf $ambiguousDesc
  */
sealed trait WaitingConnection:
	def connections: List[Connection]
	def giver: Int
	def receiver: Int
	def turn: Int
	def focus: Int
	def inferences: IdentitySet
	def symmetric: Boolean
	def ambiguousSelf: Boolean

	/** Returns the index of the next connection that still exists. */
	def getNextIndex(state: State) =
		val index = connections.indexWhere: conn =>
			state.hands(conn.reacting).contains(conn.order)

		Option.when(index != -1)(index)

	/** The upcoming connection. */
	inline def currConn = connections.head

	def withConnections(newConns: List[Connection]) = this match
		case w: RegularWC => w.copy(connections = newConns)
		case w: PositionalWC => w.copy(connections = newConns)
		case w: TrashFinesseWC => w.copy(connections = newConns)

	def isBlindTrashFinesse = this.matchesP:
		case w: TrashFinesseWC => w.needsBlindPlay

case class RegularWC(
	connections: List[Connection],
	giver: Int,
	receiver: Int,
	turn: Int,
	focus: Int,
	inference: Identity,
	symmetric: Boolean = false,
	ambiguousSelf: Boolean = false,
	/** Whether this involved an *Ambiguous Passback*. */
	ambiguousPassback: Boolean = false,
	/** Whether this involved a *Self-Passback* (where the receiver has a self-connection but hesitated for someone else). */
	selfPassback: Boolean = false
) extends WaitingConnection:
	def inferences = IdentitySet.single(inference)

case class PositionalWC(
	connections: List[Connection],
	giver: Int,
	receiver: Int,
	turn: Int,
	focus: Int,
	inference: Identity
) extends WaitingConnection:
	def inferences = IdentitySet.single(inference)
	def symmetric = false
	def ambiguousSelf = false

case class TrashFinesseWC(
	connections: List[Connection],
	giver: Int,
	receiver: Int,
	turn: Int,
	focus: Int,
	inferences: IdentitySet,
	/** The orders newly touched by the clue and thus marked trash. */
	newlyTouched: Seq[Int],
	symmetric: Boolean = false,
	ambiguousSelf: Boolean = false,
	/** Whether the target needs to see the blind play to know their card is trash. */
	needsBlindPlay: Boolean = false
) extends WaitingConnection
