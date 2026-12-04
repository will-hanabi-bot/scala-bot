package scala_bot.basics

import scala_bot.utils._

val VARIANTS_URL = "https://hanab.live/api/v1/variants"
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
	private var coloursById: Map[String, Suit] = Map()

	def stripName(name: String) =
		if name.startsWith("Dark") then
			name.drop(5)
		else if name.startsWith("Light") then
			name.drop(6)
		else
			name

	private def suitsFromJSON(suitJson: ujson.Value): Seq[(String, Suit)] =
		val obj = suitJson.obj
		val name = obj("name").str
		val id = obj.get("id").map(_.str).getOrElse(name.toLowerCase)
		val lightAbbr = obj.get("abbreviation").flatMap(_.strOpt.map(_.charAt(0).toLower))
		val light = (id, Suit(name, lightAbbr, SuitType(name)))

		val dark = obj.get("dark").map: darkVal =>
			val darkObj = darkVal.obj
			val darkName = darkObj.get("name").map(_.str).getOrElse(s"Dark $name")
			val darkAbbr = darkObj.get("abbreviation").flatMap(_.strOpt.map(_.charAt(0).toLower))
				.orElse(lightAbbr)
				.orElse(Some(name.charAt(0).toLower))
			(s"$id.dark", Suit(darkName, darkAbbr, SuitType(darkName)))

		light +: dark.toSeq

	def init(): Unit =
		val coloursJSON = ujson.read(requests.get(COLOURS_URL).text()).arr
		val suitPairs = coloursJSON.flatMap(suitsFromJSON).toSeq
		colours = suitPairs.map(_._2)
		coloursById = suitPairs.toMap

		val variantsJSON = ujson.read(requests.get(VARIANTS_URL).text()).arr
		val variantsWithRecipes = variantsJSON.zipWithIndex.map: (j, i) =>
			val recipe = j.obj.get("recipe").map(_.str)
			val variant =
				if j.obj.contains("suits") then
					Variant.fromJSON(j)
				else
					Variant.fromRecipe(i, j("name").str, recipe.get)
			(variant, recipe)

		val variants = variantsWithRecipes.map(_._1)
		variantsByName = variants.map(v => v.name -> v).toMap
		variantsById = variants.map(v => v.id -> v).toMap
		variantsByRecipe = variantsWithRecipes.collect { case (v, Some(recipe)) => recipe -> v }.toMap

	def fromRecipe(id: Int, name: String, recipe: String): Variant =
		val parts = recipe.split("_")
		val suitNames = parts.head.split("-").toVector.map: tok =>
			val segs = tok.split("\\.")
			val isDark = segs.drop(1).contains("dark")
			val isRev = segs.drop(1).contains("rev")
			val baseId = if isDark then s"${segs.head}.dark" else segs.head
			val baseName = coloursById.get(baseId).map(_.name)
				.getOrElse(throw new IllegalArgumentException(s"Unknown suit id '$baseId' in recipe '$recipe'!"))
			if isRev then s"$baseName Reversed" else baseName

		case class ModAcc(
			criticalRank: Option[Int] = None,
			clueStarved: Boolean = false,
			specialRank: Option[Int] = None,
			rainbowS: Boolean = false,
			whiteS: Boolean = false,
			pinkS: Boolean = false,
			brownS: Boolean = false,
			deceptiveS: Boolean = false,
			scarce1s: Boolean = false
		)

		val mods = parts.tail.foldLeft(ModAcc()): (acc, mod) =>
			mod match
				case "starved" => acc.copy(clueStarved = true)
				case "1scarce" => acc.copy(scarce1s = true)
				case m if m.length >= 2 && m.head.isDigit =>
					val rank = m.head - '0'
					m.tail match
						case "crit" => acc.copy(criticalRank = acc.criticalRank.orElse(Some(rank)))
						case "ra"   => acc.copy(specialRank = Some(rank), rainbowS = true)
						case "wh"   => acc.copy(specialRank = Some(rank), whiteS = true)
						case "pi"   => acc.copy(specialRank = Some(rank), pinkS = true)
						case "br"   => acc.copy(specialRank = Some(rank), brownS = true)
						case "om"   => acc.copy(specialRank = Some(rank), rainbowS = true, pinkS = true)
						case "nu"   => acc.copy(specialRank = Some(rank), whiteS = true, brownS = true)
						case "brra" => acc.copy(specialRank = Some(rank), rainbowS = true, brownS = true)
						case "whpi" => acc.copy(specialRank = Some(rank), whiteS = true, pinkS = true)
						case "de"   => acc.copy(specialRank = Some(rank), deceptiveS = true)
						case _      => acc
				case _ => acc

		Variant(
			id, name, suitNames,
			criticalRank = mods.criticalRank,
			clueStarved = mods.clueStarved,
			specialRank = mods.specialRank,
			rainbowS = mods.rainbowS,
			whiteS = mods.whiteS,
			pinkS = mods.pinkS,
			brownS = mods.brownS,
			deceptiveS = mods.deceptiveS,
			scarce1s = mods.scarce1s
		)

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
		val suitDefs = obj.get("suits").map(_.arr.flatMap(suitsFromJSON).map(_._2).toSeq).getOrElse(Variant.colours)
		fromJSON(obj("variant"), suitDefs)

	def getVariant(name: String) =
		variantsByName.get(name).getOrElse(throw new IllegalArgumentException(s"Variant '$name' not found! Were variants initialized?"))

	def getVariant(id: Int) =
		variantsById.get(id).getOrElse(throw new IllegalArgumentException(s"Variant id $id not found! Were variants initialized?"))

	def getVariantByRecipeOpt(recipe: String) =
		variantsByRecipe.get(recipe).orElse:
			Option.when(coloursById.nonEmpty)(fromRecipe(0, recipe, recipe))
