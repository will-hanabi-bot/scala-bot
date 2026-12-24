package scala_bot.basics

enum ClueKind:
	case Colour, Rank

/** Generic trait that all clues extend, containing a [[kind]] and a [[value]].
  * Provides [[ClueLike.base]] to convert to a BaseClue, [[ClueLike.fmt]] to pretty-print, and [[ClueLike.isEq]] for equality.
  */
trait ClueLike:
	def kind: ClueKind
	def value: Int

	def base: BaseClue = BaseClue(kind, value)

	def fmt(state: State, receiver: Int) =
		val clueValue = kind match
			case ClueKind.Colour => Variant.stripName(state.variant.suits(value).name).toLowerCase
			case ClueKind.Rank => value.toString
		s"($clueValue to ${state.names(receiver)})"

	def isEq(other: ClueLike): Boolean =
		kind == other.kind && value == other.value

	def isEq(kind: ClueKind, value: Int) =
		this.kind == kind && this.value == value

/** The pairing of a clue kind and value.
  * @param kind  Whether the clue is rank or colour.
  * @param value The rank of a rank clue, or the suitIndex of a colour clue.
  */
case class BaseClue(kind: ClueKind, value: Int) extends ClueLike:
	def hash: Int =
		(if kind == ClueKind.Colour then 0 else 10) + value

	def toClue(receiver: Int) =
		Clue(kind, value, receiver)

object BaseClue:
	def fromJSON(json: ujson.Value) =
		json.obj("type").str match
			case "color" => BaseClue(ClueKind.Colour, json.obj("color").num.toInt)
			case "rank"  => BaseClue(ClueKind.Rank, json.obj("rank").num.toInt)
			case other   => throw new IllegalArgumentException(s"Invalid clue kind: $other")

/** A clue that has touched a card.
  * @param kind   Whether the clue is rank or colour.
  * @param value  The rank of a rank clue, or the suitIndex of a colour clue.
  * @param giver  The index of the player who gave the clue.
  * @param turn   The turn on which the clue was given.
  */
case class CardClue(
	kind: ClueKind,
	value: Int,
	giver: Int,
	turn: Int
) extends ClueLike

/** A clue that can be given.
  * @param kind      Whether the clue is rank or colour.
  * @param value     The rank of a rank clue, or the suitIndex of a colour clue.
  * @param receiver  The index of the player to receive this clue.
  */
case class Clue(
	kind: ClueKind,
	value: Int,
	receiver: Int
) extends ClueLike:
	def fmt(state: State) =
		base.fmt(state, receiver)
