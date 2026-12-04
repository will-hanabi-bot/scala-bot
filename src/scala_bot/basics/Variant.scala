package scala_bot.basics

import scala_bot.utils._

// hanabi-live removed the full variants.json catalog; live games receive variant rules inline in gameInit.
// This test fixture is only a fallback for offline tools (replay/analyze/selfPlay/benchmark) until recipe parsing is added.
val VARIANTS_URL = "https://raw.githubusercontent.com/Hanabi-Live/hanabi-live/main/packages/game/test/variants.json"
val COLOURS_URL = "https://raw.githubusercontent.com/Hanabi-Live/hanabi-live/main/packages/game/src/json/suits.json"

val WHITISH = "White|Gray|Light|Null".r.unanchored
val RAINBOWISH = "Rainbow|Omni".r.unanchored
val PINKISH = "Pink|Omni".r.unanchored
val BROWNISH = "Brown|Muddy|Cocoa|Null".r.unanchored
val DARK = "Black|Dark|Gray|Cocoa".r.unanchored
val PRISM = "Prism".r.unanchored
val MUDDY = "Muddy|Cocoa".r.unanchored
val INVERTED = "Orange".r.unanchored
val NO_COLOUR = "White|Gray|Light|Null|Rainbow|Omni|Prism".r.unanchored

case class Variant(
	id: Int,
	name: String,
	suits: Vector[Suit],
	shortForms: Vector[Char],
	colourableSuits: Vector[Suit],
	whitish: Boolean,
	rainbowish: Boolean,
	pinkish: Boolean,
	brownish: Boolean,
	dark: Boolean,
	prism: Boolean,
	muddy: Boolean,
	inverted: Boolean,
	criticalRank: Option[Int],
	clueStarved: Boolean,
	specialRank: Option[Int],
	rainbowS: Boolean,
	whiteS: Boolean,
	pinkS: Boolean,
	brownS: Boolean,
	deceptiveS: Boolean,
	scarce1s: Boolean
):
	val allIds =
		for
			suitIndex <- 0 until suits.length
			rank      <- 1 to 5
		yield
			Identity(suitIndex, rank)

	def touchPossibilities(clue: BaseClue) =
		allIds.filter(idTouched(_, clue))

	def cardCount(id: Identity): Int =
		val Identity(suitIndex, rank) = id
		if suits(suitIndex).suitType.dark || criticalRank.contains(rank) then
			1
		else if rank == 1 && scarce1s then
			2
		else
			Vector(3, 2, 2, 2, 1)(rank - 1)

	def totalCards = allIds.summing(cardCount)

	def idTouched(id: Identity, clue: ClueLike): Boolean =
		val Identity(suitIndex, rank) = id
		val suit = suits(suitIndex)

		if clue.kind == ClueKind.Colour then
			if suit.suitType.rainbowish then
				return true

			if suit.suitType.whitish then
				return false

			if specialRank.contains(rank) then
				if rainbowS then
					return true

				if whiteS then
					return false

			if suit.suitType.prism then
				return ((rank - 1) % colourableSuits.length) == clue.value

			suits(suitIndex) == colourableSuits(clue.value)
		else
			if suit.suitType.pinkish then
				return true

			if suit.suitType.brownish then
				return false

			if specialRank.contains(rank) then
				if pinkS then
					return rank != clue.value

				if brownS then
					return false

				if deceptiveS then
					return (suitIndex % 4) + (if rank == 1 then 2 else 1) == clue.value

			rank == clue.value

	def cardTouched(card: Identifiable, clue: ClueLike) =
		card.id().exists(idTouched(_, clue))

case class SuitType(
	whitish: Boolean,
	rainbowish: Boolean,
	pinkish: Boolean,
	brownish: Boolean,
	dark: Boolean,
	prism: Boolean,
	muddy: Boolean,
	inverted: Boolean
)

object SuitType:
	def apply(name: String): SuitType =
		SuitType(
			WHITISH.matches(name),
			RAINBOWISH.matches(name),
			PINKISH.matches(name),
			BROWNISH.matches(name),
			DARK.matches(name),
			PRISM.matches(name),
			MUDDY.matches(name),
			INVERTED.matches(name)
		)

case class Suit(
	name: String,
	abbreviation: Option[Char],
	suitType: SuitType
)

object Variant:
	private var variantsByName: Map[String, Variant] = Map()
	private var variantsById: Map[Int, Variant] = Map()
	private var variantsByRecipe: Map[String, Variant] = Map()
	private var colours: Seq[Suit] = Seq()

	def stripName(name: String) =
		if name.startsWith("Dark") then
			name.drop(5)
		else if name.startsWith("Light") then
			name.drop(6)
		else
			name

	private def suitFromJSON(suitJson: ujson.Value): Suit =
		Suit(
			suitJson("name").str,
			suitJson.obj.get("abbreviation").flatMap(_.strOpt.map(_.charAt(0).toLower)),
			SuitType(suitJson("name").str)
		)

	def init(): Unit =
		val variantsJSON = ujson.read(requests.get(VARIANTS_URL).text()).arr
		val coloursJSON = ujson.read(requests.get(COLOURS_URL).text()).arr

		colours = coloursJSON.map(suitFromJSON).toSeq

		val variantsWithRecipes = variantsJSON.map(j => (Variant.fromJSON(j), j.obj.get("recipe").map(_.str)))
		val variants = variantsWithRecipes.map(_._1)
		variantsByName = variants.map(v => v.name -> v).toMap
		variantsById = variants.map(v => v.id -> v).toMap
		variantsByRecipe = variantsWithRecipes.collect { case (v, Some(recipe)) => recipe -> v }.toMap

	def apply(
		id: Int,
		name: String,
		suitNames: Vector[String],
		shorts: Option[Vector[Char]] = None,
		criticalRank: Option[Int] = None,
		clueStarved: Boolean = false,
		specialRank: Option[Int] = None,
		rainbowS: Boolean = false,
		whiteS: Boolean = false,
		pinkS: Boolean = false,
		brownS: Boolean = false,
		deceptiveS: Boolean = false,
		scarce1s: Boolean = false,
		suitDefs: Seq[Suit] = Variant.colours
	): Variant =
		val (suits, shortForms, colourableSuits) = shorts match
			case Some(shortForms) =>
				val suits = suitNames.zipWithIndex.map((name, i) => Suit(name, Some(shortForms(i)), SuitType(name)))
				val colourableSuits = suits.filterNot(suit => NO_COLOUR.matches(suit.name))
				(suits, shortForms, colourableSuits)
			case None =>
				suitNames.foldLeft((Vector.empty[Suit], Vector.empty[Char], Vector.empty[Suit])):
					case ((suits, shortForms, colourableSuits), name) =>
						val colour = suitDefs.find(_.name == name).orElse(Variant.colours.find(_.name == name))

						val short: Char = name match
							case "Black" => 'k'
							case "Pink" => 'i'
							case "Brown" => 'n'
							case _ =>
								val abbreviation = colour.flatMap(_.abbreviation).getOrElse(name.charAt(0).toLower)
								if !shortForms.contains(abbreviation) then
									abbreviation
								else
									name.toLowerCase.find(c => c.isLetter && !shortForms.contains(c))
										.orElse(('a' to 'z').find(!shortForms.contains(_)))
										.getOrElse:
											throw new IllegalArgumentException(s"No unused character found for suit '$name' in $suitNames!")

						val suit = colour.getOrElse:
							Suit(name, Some(short), SuitType(name))

						if NO_COLOUR.matches(name) then
							(suits :+ suit, shortForms :+ short, colourableSuits)
						else
							(suits :+ suit, shortForms :+ short, colourableSuits :+ suit)

		Variant(id, name, suits, shortForms, colourableSuits,
			suits.exists(_.suitType.whitish),
			suits.exists(_.suitType.rainbowish || rainbowS),
			suits.exists(_.suitType.pinkish || pinkS),
			suits.exists(_.suitType.brownish),
			suits.exists(_.suitType.dark),
			suits.exists(_.suitType.prism),
			suits.exists(_.suitType.muddy),
			suits.exists(_.suitType.inverted),
			criticalRank,
			clueStarved, specialRank, rainbowS, whiteS, pinkS, brownS, deceptiveS, scarce1s)

	def fromJSON(json: ujson.Value, suitDefs: Seq[Suit] = Variant.colours): Variant =
		val obj = json.obj
		val criticalRank = obj.get("criticalRanks").flatMap(_.arr.headOption.map(_.num.toInt))
			.orElse(obj.get("criticalRank").map(_.num.toInt))
		val specialRankObj = obj.get("specialRanks").flatMap(_.arr.headOption.map(_.obj))
		val specialRank = specialRankObj.map(_("rank").num.toInt)
			.orElse(obj.get("specialRank").map(_.num.toInt))
		Variant(
			json("id").num.toInt,
			json("name").str,
			json("suits").arr.map(_.str).toVector,
			criticalRank = criticalRank,
			clueStarved = obj.get("clueStarved").map(_.bool).getOrElse(false),
			specialRank = specialRank,
			rainbowS = specialRankObj.flatMap(_.get("allClueColors")).map(_.bool)
				.orElse(obj.get("specialRankAllClueColors").map(_.bool)).getOrElse(false),
			whiteS = specialRankObj.flatMap(_.get("noClueColors")).map(_.bool)
				.orElse(obj.get("specialRankNoClueColors").map(_.bool)).getOrElse(false),
			pinkS = specialRankObj.flatMap(_.get("allClueRanks")).map(_.bool)
				.orElse(obj.get("specialRankAllClueRanks").map(_.bool)).getOrElse(false),
			brownS = specialRankObj.flatMap(_.get("noClueRanks")).map(_.bool)
				.orElse(obj.get("specialRankNoClueRanks").map(_.bool)).getOrElse(false),
			deceptiveS = specialRankObj.flatMap(_.get("deceptive")).map(_.bool)
				.orElse(obj.get("specialRankDeceptive").map(_.bool)).getOrElse(false),
			scarce1s = obj.get("scarceOnes").map(_.bool).getOrElse(false),
			suitDefs = suitDefs
		)

	def fromRulesJSON(json: ujson.Value): Variant =
		val obj = json.obj
		val suitDefs = obj.get("suits").map(_.arr.map(suitFromJSON).toSeq).getOrElse(Variant.colours)
		fromJSON(obj("variant"), suitDefs)

	def getVariant(name: String) =
		variantsByName.get(name).getOrElse(throw new IllegalArgumentException(s"Variant '$name' not found! Were variants initialized?"))

	def getVariant(id: Int) =
		variantsById.get(id).getOrElse(throw new IllegalArgumentException(s"Variant id $id not found! Were variants initialized?"))

	def getVariantByRecipeOpt(recipe: String) =
		variantsByRecipe.get(recipe)
