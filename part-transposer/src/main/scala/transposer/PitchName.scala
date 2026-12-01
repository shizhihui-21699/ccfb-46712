package transposer

/** A diatonic letter C..B. `index` is its position within an octave (C=0 ... B=6). */
enum PitchName(val index: Int, val canonical: String):
  case C extends PitchName(0, "C")
  case D extends PitchName(1, "D")
  case E extends PitchName(2, "E")
  case F extends PitchName(3, "F")
  case G extends PitchName(4, "G")
  case A extends PitchName(5, "A")
  case B extends PitchName(6, "B")

object PitchName:
  /** Natural pitch classes on the circle C D E F G A B. */
  val naturalSemis: Map[PitchName, Int] =
    Map(C -> 0, D -> 2, E -> 4, F -> 5, G -> 7, A -> 9, B -> 11)

  def fromIndex(i: Int): PitchName = fromOrdinal(((i % 7) + 7) % 7)

/** Major / minor tonality. Mode only affects key-signature spelling, never intervals. */
enum Mode(val label: String):
  case Major extends Mode("major")
  case Minor extends Mode("minor")

object Mode:
  def parse(s: String): Option[Mode] =
    s.trim.toLowerCase match
      case "major" | "maj" | "M" => Some(Major)
      case "minor" | "min" | "m" => Some(Minor)
      case _                     => None

/**
 * A spelled pitch: a diatonic letter plus an alteration in semitones relative to
 * the natural letter. 0 = natural, +1 sharp, -1 flat, +2 double sharp, -2 double flat.
 * `octave` is scientific pitch notation octave (middle C = C4).
 */
final case class SpelledPitch(letter: PitchName, alteration: Int, octave: Int):
  require(alteration >= -2 && alteration <= 2,
    s"alteration out of [-2,2]: $alteration")

  /** Concert-pitch MIDI number (A4 = 69). Correct for any alteration incl. doubles. */
  val midi: Int =
    (octave + 1) * 12 + PitchName.naturalSemis(letter) + alteration

  /**
   * Canonical ABC-style token, e.g. C4, F#5, Gb3, C##6, Dbb4.
   * The octave follows the letter after any accidental.
   */
  def name: String =
    val acc = alteration match
      case 2  => "##"
      case 1  => "#"
      case -1 => "b"
      case -2 => "bb"
      case _  => ""
    s"${letter.canonical}$acc$octave"

  /** Shift by whole octaves without touching spelling. */
  def shiftOctave(n: Int): SpelledPitch = copy(octave = octave + n)

object SpelledPitch:
  private val Token =
    """^([A-Ga-g])(##|#|bb|b)?(-?\d+)$""".r

  /** Parse tokens like "C4", "F#5", "Gbb3", "C##6". */
  def parse(token: String): Either[String, SpelledPitch] = token.trim match
    case Token(letter, acc, oct) =>
      val alt = acc match
        case null      => 0
        case "#"       => 1
        case "##"      => 2
        case "b"       => -1
        case "bb"      => -2
        case other     => return Left(s"unknown accidental '$other' in '$token'")
      val name = PitchName.valueOf(letter.toUpperCase)
      Right(SpelledPitch(name, alt, oct.toInt))
    case other => Left(s"not a spelled pitch: '$other' (expected e.g. C4, F#5, Gbb3)")
