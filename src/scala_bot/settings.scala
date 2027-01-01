package scala_bot

val BOT_VERSION = "v1.6.1 (scala-bot)"
val MAX_H_LEVEL = 14

enum Convention:
	case Reactor
	case RefSieve
	case HGroup(level: Int, mode2p: Boolean)

	override def toString: String = this match
		case Reactor               => "Reactor1"
		case RefSieve              => "RefSieve"
		case HGroup(level, mode2p) => s"HGroup$level${if mode2p then " 2p" else ""}"

val reactorPattern = """(?i)Reactor1?""".r.unanchored
val refSievePattern = """(?i)RefSieve|rs""".r.unanchored
val HGroupPattern = """(?i)HGroup(\d+)( 2p)?""".r.unanchored
val levelOnlyPattern = """(\d+)( 2p)?""".r.unanchored

object Convention:
	def makeH(level: Int, mode2p: Boolean): Either[String, Convention] =
		if level < 1 || level > MAX_H_LEVEL then
			Left(s"scala-bot can only play HGroup between levels 1-$MAX_H_LEVEL.")
		else
			Right(Convention.HGroup(level, mode2p))

	def from(s: String): Either[String, Convention] =
		s match
			case reactorPattern()                => Right(Convention.Reactor)
			case refSievePattern()               => Right(Convention.RefSieve)
			case HGroupPattern(level, mode2p)    => makeH(if level == null then 1 else level.toInt, mode2p != null)
			case levelOnlyPattern(level, mode2p) => makeH(if level == null then 1 else level.toInt, mode2p != null)
			case _ => Left(s"Unrecognized convention $s. Supported: HGroup[1-$MAX_H_LEVEL], RefSieve, Reactor1.")

def infoNote(convention: Convention): String =
	s"[INFO: $BOT_VERSION, ${convention}]"

val infoNotePattern = """\[INFO: .*?, (\w+)\]""".r.unanchored

def parseConventionFromNote(note: String): Option[Convention] =
	note match
		case infoNotePattern(conv) if conv != null => Convention.from(conv).toOption
		case _ => None
