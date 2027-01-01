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

enum VarMod:
	case Whitish, Rainbowish, Pinkish, Brownish, Dark, Prism, Deceptive, Reversed, Inverted, Scarce, Critical, Abundant

object VarMod:
	def extract(name: String): List[VarMod] =
		List(
			Option.when(WHITISH.matches(name))(VarMod.Whitish),
			Option.when(RAINBOWISH.matches(name))(VarMod.Rainbowish),
			Option.when(PINKISH.matches(name))(VarMod.Pinkish),
			Option.when(BROWNISH.matches(name))(VarMod.Brownish),
			Option.when(DARK.matches(name))(VarMod.Dark),
			Option.when(PRISM.matches(name))(VarMod.Prism),
			Option.when(INVERTED.matches(name))(VarMod.Inverted)
		).flatten

enum GameMod:
	case DeckPlays, EmptyClues, ExtraCard, LessCard, Speedrun

case class VarColour(
	name: String,
	abbreviation: Option[Char]
)

case class Suit(
	name: String,
	abbreviation: Char,
	mods: List[VarMod]
):
	def whitish = mods.contains(VarMod.Whitish)
	def rainbowish = mods.contains(VarMod.Rainbowish)
	def pinkish = mods.contains(VarMod.Pinkish)
	def brownish = mods.contains(VarMod.Brownish)
	def dark = mods.contains(VarMod.Dark)
	def prism = mods.contains(VarMod.Prism)
	def inverted = mods.contains(VarMod.Inverted)

case class Variant(
	name: String,
	recipe: String,
	suits: Vector[Suit],
	clueStarved: Boolean = false,
	rankMods: Vector[List[VarMod]] = Vector.fill(6)(Nil),
	gameMods: List[GameMod] = Nil
):
	val whitish = suits.exists(_.whitish)
	val rainbowish = suits.exists(_.rainbowish) || rankMods.exists(_.contains(VarMod.Rainbowish))
	val pinkish = suits.exists(_.pinkish) || rankMods.exists(_.contains(VarMod.Pinkish))
	val brownish = suits.exists(_.brownish)
	val muddy = suits.exists(s => s.rainbowish && s.brownish)
	val dark = suits.exists(_.dark)
	val inverted = suits.exists(_.inverted)

	val deckPlays = gameMods.contains(GameMod.DeckPlays)
	val emptyClues = gameMods.contains(GameMod.EmptyClues)
	val oneLessCard = gameMods.contains(GameMod.LessCard)
	val oneExtraCard = gameMods.contains(GameMod.ExtraCard)
	val speedrun = gameMods.contains(GameMod.Speedrun)

	val colourableSuits = suits.filterNot(suit => NO_COLOUR.matches(suit.name))

	val allIds = IdentitySet.from:
		for
			suitIndex <- 0 until suits.length
			rank      <- 1 to 5
		yield
			Identity(suitIndex, rank)

	def touchPossibilities(clue: BaseClue) =
		allIds.filter(idTouched(_, clue))

	def cardCount(id: Identity): Int =
		val Identity(suitIndex, rank) = id
		if suits(suitIndex).dark || rankMods(rank).contains(VarMod.Critical) then
			1
		else if rank == 1 && rankMods(rank).contains(VarMod.Scarce) then
			2
		else
			Vector(3, 2, 2, 2, 1)(rank - 1) + (if rankMods(rank).contains(VarMod.Abundant) then 1 else 0)

	def totalCards = allIds.summing(cardCount)

	def idTouched(id: Identity, clue: ClueLike): Boolean =
		val Identity(suitIndex, rank) = id
		val suit = suits(suitIndex)
		val mods = rankMods(rank)

		if clue.kind == ClueKind.Colour then
			if suit.rainbowish then
				return true

			if suit.whitish then
				return false

			if mods.contains(VarMod.Rainbowish) then
				return true

			if mods.contains(VarMod.Whitish) then
				return false

			if suit.prism then
				return ((rank - 1) % colourableSuits.length) == clue.value

			suit == colourableSuits(clue.value)
		else
			if suit.pinkish then
				return true

			if suit.brownish then
				return false

			if mods.contains(VarMod.Pinkish) then
				return rank != clue.value

			if mods.contains(VarMod.Brownish) then
				return false

			if mods.contains(VarMod.Deceptive) then
				return (suitIndex % 4) + (if rank == 1 then 2 else 1) == clue.value

			rank == clue.value

	def cardTouched(card: Identifiable, clue: ClueLike) =
		card.id().exists(idTouched(_, clue))

object Variant:
	private var variantsByRecipe: Map[String, Variant] = Map()
	private var coloursById: Map[String, VarColour] = Map()

	def create(name: String, suitNames: Vector[String], shortForms: Vector[Char]): Variant =
		val suits = suitNames.zipWithIndex.map: (name, i) =>
			Suit(name, shortForms(i), VarMod.extract(name))

		Variant(name, "", suits)

	def stripName(name: String) =
		if name.startsWith("Dark") then
			name.drop(5)
		else if name.startsWith("Light") then
			name.drop(6)
		else
			name

	private def readColours(json: ujson.Value): List[(String, VarColour)] =
		val obj = json.obj
		val name = obj("name").str
		val id = obj.get("id").map(_.str).getOrElse(name.toLowerCase)
		val lightAbbr = obj.get("abbreviation").flatMap(_.strOpt.map(_.charAt(0).toLower))
		val light = (id, VarColour(name, lightAbbr))

		obj.get("dark").fold(List(light)): darkVal =>
			val darkObj = darkVal.obj
			val darkName = darkObj.get("name").map(_.str).getOrElse(s"Dark $name")
			val darkAbbr = darkObj.get("abbreviation").flatMap(_.strOpt.map(_.charAt(0).toLower))
				.orElse(lightAbbr)
				.orElse(Some(name.charAt(0).toLower))

			val dark = (s"$id.dark", VarColour(darkName, darkAbbr))
			List(light, dark)

	def init(): Unit =
		val coloursJSON = ujson.read(requests.get(COLOURS_URL).text()).arr
		val suitPairs = coloursJSON.flatMap(readColours)
		coloursById = suitPairs.toMap

		val variantsJSON = ujson.read(requests.get(VARIANTS_URL).text()).arr
		val variantsWithRecipes = variantsJSON.map: json =>
			val recipe = json("recipe").str
			val variant = Variant.fromRecipe(json("name").str, recipe)
			(recipe, variant)

		variantsByRecipe = variantsWithRecipes.toMap

	def fromRecipe(name: String, recipe: String): Variant =
		val Array(suitStrs, modStrs*) = recipe.split("_").runtimeChecked

		val suits = suitStrs.split("-").foldLeft(Vector.empty[Suit]): (suits, tok) =>
			val Array(name, mods*) = tok.split("\\.").runtimeChecked
			val baseId = if mods.contains("dark") then s"$name.dark" else name

			val colour = coloursById.getOrElse(baseId, throw new IllegalArgumentException(s"Unknown suit id '$baseId' in recipe '$recipe'!"))
			val fullName = colour.name
				.when(_ => mods.contains("rev")): s =>
					s"$s Reversed"
				.when(_ => mods.contains("inv")): s =>
					s"$s Inverted"

			val shortName = if colour.name.startsWith("Dark") then colour.name.drop(5) else colour.name

			val short = shortName match
				case "Black" => 'k'
				case "Pink" => 'i'
				case "Brown" => 'n'
				case _ =>
					val attemptChars = colour.abbreviation.concat(shortName.toLowerCase)
					attemptChars.find(c => !suits.exists(_.abbreviation == c)).getOrElse:
						throw new IllegalArgumentException(s"No unused character found for suit '${colour.name}'!")

			(suits :+ Suit(fullName, short, VarMod.extract(colour.name)))

		val initial = (Vector.fill(6)((List.empty[VarMod])), List.empty[GameMod])
		val (rankMods, gameMods) = modStrs.foldLeft(initial): (acc, mod) =>
			val (rankMods, gameMods) = acc
			mod match
				case "1scarce" =>
					(rankMods.updated(1, VarMod.Scarce +: rankMods(1)), gameMods)
				case m if m.length >= 2 && m.head.isDigit =>
					val rank = m.head - '0'
					val varMods = m.tail match
						case "crit" => List(VarMod.Critical)
						case "ra"   => List(VarMod.Rainbowish)
						case "wh"   => List(VarMod.Whitish)
						case "pi"   => List(VarMod.Pinkish)
						case "br"   => List(VarMod.Brownish)
						case "om"   => List(VarMod.Rainbowish, VarMod.Pinkish)
						case "nu"   => List(VarMod.Whitish, VarMod.Brownish)
						case "brra" => List(VarMod.Rainbowish, VarMod.Brownish)
						case "whpi" => List(VarMod.Whitish, VarMod.Pinkish)
						case "de"   => List(VarMod.Deceptive)
						case "abundant" => List(VarMod.Abundant)
						case _      => Nil
					(rankMods.updated(rank, rankMods(rank) ++ varMods), gameMods)
				case "emptyclues" =>
					(rankMods, GameMod.EmptyClues +: gameMods)
				case "deckplays" =>
					(rankMods, GameMod.DeckPlays +: gameMods)
				case "lesscard" =>
					(rankMods, GameMod.LessCard +: gameMods)
				case "extracard" =>
					(rankMods, GameMod.ExtraCard +: gameMods)
				case _ => acc

		val clueStarved = modStrs.contains("starved")

		Variant(name, recipe, suits, clueStarved, rankMods, gameMods)

	def getVariantByRecipe(recipe: String) =
		if variantsByRecipe.isEmpty then
			throw new IllegalArgumentException(s"Variant '$recipe' not found! Were variants initialized?")
		variantsByRecipe.get(recipe).getOrElse(Variant.fromRecipe("new variant", recipe))

	def getVariantByName(name: String) =
		variantsByRecipe.values.find(_.name == name).getOrElse(throw new IllegalArgumentException(s"Variant '$name' not found! Were variants initialized?"))
