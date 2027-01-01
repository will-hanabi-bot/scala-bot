package scala_bot.utils

import scala_bot.basics._
import scala_bot.lib.FastBitSet

final class Lazy[A](init: => A):
	lazy val value: A = init

/** A simple for loop. */
inline def loop(
	inline start: Int,
	inline cond: Int => Boolean,
	inline advance: Int => Int
)(inline body: Int => Unit) =
	var i = start
	while cond(i) do
		body(i)
		i = advance(i)

/** A simple for loop which only executes the body if the condition is true. */
inline def loopIf(
	inline start: Int,
	inline cond: Int => Boolean,
	inline advance: Int => Int,
	inline only: Int => Boolean = _ => true
)(inline body: Int => Unit) =
	var i = start
	while cond(i) do
		if only(i) then
			body(i)
		i = advance(i)

def indent(depth: Int) =
	(0 until depth).map(_ => "| ").mkString

extension [A](a: A)
	/** Executes [[ifTrue]] if the condition is true, otherwise [[ifFalse]]. */
	def cond[B](condition: A => Boolean)(ifTrue: A => B)(ifFalse: A => B): B =
		if condition(a) then ifTrue(a) else ifFalse(a)

	/** Executes [[f]] if the condition is true, otherwise returns itself. */
	inline def when(inline condition: A => Boolean)(inline f: A => A): A =
		if condition(a) then f(a) else a

	/** Returns true if the partial function matches and evaluates to true. */
	def matchesP(cond: PartialFunction[A, Boolean]): Boolean =
		cond.applyOrElse(a, _ => false)

	/** Returns the given function applied to this. */
	inline def pipe[B](inline f: A => B): B = f(a)

	/** Applies the given function to this, but returns the original value of this. */
	inline def tap(inline f: A => Unit): A = { f(a); a }

extension[A](it: Iterator[A])
	/** Returns true if any element causes the partial function to match and evaluate to true. */
	def existsM(cond: PartialFunction[A, Boolean]): Boolean =
		it.fastExists(_.matchesP(cond))

	inline def fastForeach(inline f: A => Unit): Unit =
		while it.hasNext do
			f(it.next())

	inline def fastForall(inline f: A => Boolean): Boolean =
		var satisfied = true

		while it.hasNext && satisfied do
			if !f(it.next()) then
				satisfied = false
		satisfied

	inline def fastCount(inline f: A => Boolean): Int =
		var res = 0
		while it.hasNext do
			if f(it.next()) then
				res += 1
		res

	inline def fastExists(inline f: A => Boolean): Boolean =
		var exists = false
		while it.hasNext && !exists do
			if f(it.next()) then
				exists = true
		exists

	/** A left fold, but the reducer must return an Either wrapping the result.
	  * Left() means that the fold should stop.
	  * Right() means to continue reducing.
	  */
	def foldLeftOpt[B](initial: B)(reducer: (acc: B, curr: A) => Either[B, B]): B =
		var acc = initial

		while it.hasNext do
			reducer(acc, it.next()) match
				case Left(res) =>   return res
				case Right(next) => acc = next
		acc

	/** Returns the first defined result when applying the given function to each element. */
	def findSome[B](f: A => Option[B]): Option[B] =
		while it.hasNext do
			val res = f(it.next())
			if res.isDefined then
				return res

		return None

	/** Returns the sum of all elements transformed with the given function. */
	def summing[N](f: A => N)(using numeric: Numeric[N]) =
		var res = numeric.zero
		while it.hasNext do
			res = numeric.plus(res, f(it.next()))
		res

	/** Returns max(default, max of all elements transformed with the given function). */
	def maximizing[N](default: N)(f: A => N)(using numeric: Numeric[N]) =
		var currMax = default
		while it.hasNext do
			currMax = numeric.max(currMax, f(it.next()))
		currMax

	/** Returns min(default, min of all elements transformed with the given function). */
	def minimizing[N](default: N)(f: A => N)(using numeric: Numeric[N]) =
		var currMin = default
		while it.hasNext do
			currMin = numeric.min(currMin, f(it.next()))
		currMin

extension [A](a: Iterable[A])
	/** Returns true if any element causes the partial function to match and evaluate to true. */
	def existsM(cond: PartialFunction[A, Boolean]): Boolean =
		a.iterator.fastExists(_.matchesP(cond))

	/** A left fold, but the reducer must return an Either wrapping the result.
	  * Left() means that the fold should stop.
	  * Right() means to continue reducing.
	  */
	def foldLeftOpt[B](initial: B)(reducer: (acc: B, curr: A) => Either[B, B]): B =
		a.iterator.foldLeftOpt(initial)(reducer)

	/** Returns the first defined result when applying the given function to each element. */
	def findSome[B](f: A => Option[B]): Option[B] =
		a.iterator.findSome(f)

	/** Returns the sum of all elements transformed with the given function. */
	def summing[N](f: A => N)(using numeric: Numeric[N]) =
		val it = a.iterator
		var res = numeric.zero

		while it.hasNext do
			res = numeric.plus(res, f(it.next()))

		res

	/** Returns max(default, max of all elements transformed with the given function). */
	def maximizing[N](default: N)(f: A => N)(using numeric: Numeric[N]) =
		val it = a.iterator
		var currMax = default

		while it.hasNext do
			currMax = numeric.max(currMax, f(it.next()))

		currMax

	/** Returns min(default, min of all elements transformed with the given function). */
	def minimizing[N](default: N)(f: A => N)(using numeric: Numeric[N]) =
		val it = a.iterator
		var currMin = default

		while it.hasNext do
			currMin = numeric.min(currMin, f(it.next()))

		currMin

extension [A](iter: Iterable[A])(using numeric: Numeric[A])
	def maxIf[N](cond: A => Boolean, initial: A): A =
		val it = iter.iterator
		var max = initial

		while it.hasNext do
			val value = it.next()
			if cond(value) then
				max = numeric.max(max, value)

		max

extension [A](seq: IndexedSeq[A])
	inline def fastMap[B](inline f: A => B): IndexedSeq[B] =
		var res = IndexedSeq.empty[B]
		var i = 0

		while i < seq.length do
			res = res :+ f(seq(i))
			i += 1
		res

	inline def fastFilter(inline f: A => Boolean): IndexedSeq[A] =
		var res = IndexedSeq.empty[A]
		var i = 0

		while i < seq.length do
			if f(seq(i)) then
				res = res :+ seq(i)
			i += 1
		res

extension [A](seq: IndexedSeq[A])(using numeric: Numeric[A])
	inline def fastSum: A =
		var i = 0
		var sum = numeric.zero

		while i < seq.length do
			sum = numeric.plus(sum, seq(i))
			i += 1
		sum

private def visibleMatch(
	player: Player,
	id: Identity,
	infer: Boolean,
	symmetric: Boolean,
	assume: Boolean,
	excludeOrder: Int,
	order: Int,
	extraExclude: FastBitSet
): Boolean =
	order != excludeOrder &&
	!extraExclude.contains(order) &&
	player.thoughts(order).matches(id, infer, symmetric = symmetric, assume = assume)

private def getExtraExclude(player: Player, excludeOrder: Int) =
	if excludeOrder == -1 then FastBitSet.empty
	else
		var exclude = FastBitSet.empty
		var rest = player.links

		while rest.nonEmpty do
			val link = rest.head
			val orders = link.getOrders

			if orders.contains(excludeOrder) then
				exclude = exclude.union(orders)

			rest = rest.tail

		exclude

/** Returns the orders of cards matching the given id, that this player can see in anyone's hands. */
def visibleFind(
	state: State,
	player: Player,
	id: Identity,
	infer: Boolean = false,
	symmetric: Boolean = false,
	assume: Boolean = false,
	excludeOrder: Int = -1
): List[Int] =
	val extraExclude = getExtraExclude(player, excludeOrder)
	val orders = List.newBuilder[Int]

	loop(0, _ < state.numPlayers, _ + 1): playerIndex =>
		val hand = state.hands(playerIndex)
		val playerSymmetric = symmetric || playerIndex == player.playerIndex

		loop(0, _ < hand.length, _ + 1): i =>
			val order = hand(i)
			if visibleMatch(player, id, infer, playerSymmetric, assume, excludeOrder, order, extraExclude) then
				orders += order

	orders.result()

/** Returns whether a card exists that matches the given id, that this player can see in anyone's hands. */
def visibleExists(
	state: State,
	player: Player,
	id: Identity,
	infer: Boolean = false,
	symmetric: Boolean = false,
	assume: Boolean = false,
	excludeOrder: Int = -1,
	cond: (playerIndex: Int, order: Int) => Boolean = (_, _) => true
): Boolean =
	val extraExclude = getExtraExclude(player, excludeOrder)

	loop(0, _ < state.numPlayers, _ + 1): playerIndex =>
		val hand = state.hands(playerIndex)
		val playerSymmetric = symmetric || playerIndex == player.playerIndex

		loop(0, _ < hand.length, _ + 1): i =>
			val order = hand(i)
			if visibleMatch(player, id, infer, playerSymmetric, assume, excludeOrder, order, extraExclude) && cond(playerIndex, order) then
				return true

	false

/** Returns all player indices between the start (inclusive) and end (exclusive, or inclusive if `inclusive` is true) in play order. */
def playersUntil(numPlayers: Int, start: Int, `end`: Int, inclusive: Boolean = false) =
	val until = Iterator.iterate(start)(i => (i + 1) % numPlayers).takeWhile(_ != `end`)
	if inclusive then until ++ Iterator.single(`end`) else until

def inBetween(numPlayers: Int, playerIndex: Int, start: Int, `end`: Int) =
	playersUntil(numPlayers, start, `end`).contains(playerIndex)
