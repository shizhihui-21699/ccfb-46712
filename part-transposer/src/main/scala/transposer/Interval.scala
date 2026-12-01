package transposer

/**
 * A diatonic interval described the way musicians think of it: a degree (1=unison,
 * 2=second, ... 8=octave) plus a quality, and an explicit direction.
 *
 * Applying the interval moves the letter by (degree-1) diatonic steps first, and only
 * then works out the alteration. Two intervals with the same semitone count but
 * different degrees (e.g. augmented 2nd vs minor 3rd) therefore produce different
 * spellings, which is exactly what notation requires.
 */
final case class Interval(degree: Int, quality: IntervalQuality, direction: Direction):
  require(degree >= 1, s"interval degree must be >= 1, got $degree")

  /** Diatonic letter steps, signed. */
  val letterSteps: Int = direction.sign * (degree - 1)

  /**
   * Semitone offset of this *quality* relative to the major/perfect reference,
   * before direction is applied.
   */
  private def qualityOffset: Int =
    val perfect = Set(1, 4, 5, 8)
    val isPerfect = perfect.contains(((degree - 1) % 7) + 1) || degree % 7 == 1
    if isPerfect then
      quality match
        case IntervalQuality.Diminished => -1
        case IntervalQuality.Perfect    => 0
        case IntervalQuality.Augmented  => 1
        case q => throw new IllegalArgumentException(s"$q cannot apply to a perfect interval")
    else
      quality match
        case IntervalQuality.Diminished => -2
        case IntervalQuality.Minor      => -1
        case IntervalQuality.Major      => 0
        case IntervalQuality.Augmented  => 1
        case q => throw new IllegalArgumentException(s"$q cannot apply to a major/minor interval")

  /** Total signed semitone count of the interval. */
  val semitones: Int =
    val base = Interval.naturalSemitones(degree) + qualityOffset
    direction.sign * base

  /** Apply this interval to a spelled pitch, keeping a fully diatonic spelling. */
  def apply(p: SpelledPitch): SpelledPitch =
    // Absolute diatonic index: 7 steps per octave plus the letter's place in C..B.
    val rawIndex = p.octave * 7 + p.letter.index + letterSteps
    val newLetter = PitchName.fromIndex(rawIndex)
    val newOctave = Math.floorDiv(rawIndex, 7)
    // MIDI of the natural form of the target letter in the target octave.
    val naturalTargetMidi = (newOctave + 1) * 12 + PitchName.naturalSemis(newLetter)
    val newAlteration = (p.midi + semitones) - naturalTargetMidi
    SpelledPitch(newLetter, newAlteration, newOctave)

enum IntervalQuality:
  case Diminished, Minor, Major, Perfect, Augmented

enum Direction(val sign: Int):
  case Up   extends Direction(1)
  case Down extends Direction(-1)

object Interval:
  /**
   * Semitones of the natural (unaltered) interval of a given degree,
   * e.g. degree 3 -> 4 (C to E natural), degree 5 -> 7 (C to G).
   */
  def naturalSemitones(degree: Int): Int =
    val d = ((degree - 1) % 7 + 7) % 7 // 0..6 diatonic steps
    val start = PitchName.C.index
    val endLetter = PitchName.fromIndex(start + d)
    val octaves = (degree - 1) / 7
    octaves * 12 + (PitchName.naturalSemis(endLetter) - PitchName.naturalSemis(PitchName.C))

  /**
   * Parse strings such as "M2", "P5", "m3", "A4", "d5", "M9", "P8",
   * optionally signed ("-M2" / "M2 down") for direction.
   * Plain positive intervals are upwards.
   */
  def parse(text: String): Either[String, Interval] =
    val s = text.trim
    val (body, dir) =
      if s.startsWith("-") then (s.drop(1), Direction.Down)
      else if s.toLowerCase.endsWith(" down") then (s.dropRight(5).trim, Direction.Down)
      else if s.toLowerCase.endsWith(" up") then (s.dropRight(3).trim, Direction.Up)
      else (s, Direction.Up)
    if body.isEmpty then return Left(s"empty interval in '$text'")
    val q: IntervalQuality = body.head match
      case 'P' | 'p' => IntervalQuality.Perfect
      case 'M'       => IntervalQuality.Major
      case 'm'       => IntervalQuality.Minor
      case 'A' | 'a' => IntervalQuality.Augmented
      case 'd'       => IntervalQuality.Diminished
      case other     => return Left(s"unknown interval quality '$other' in '$text'")
    body.tail.toIntOption match
      case Some(deg) if deg >= 1 => Right(Interval(deg, q, dir))
      case _                     => Left(s"bad interval degree in '$text'")
