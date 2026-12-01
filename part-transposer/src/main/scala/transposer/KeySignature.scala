package transposer

/**
 * A key signature expressed on the circle of fifths: `fifths` is the number of
 * sharps (positive) or flats (negative) of its major form, so C major / A minor = 0,
 * G major = 1, F major = -1, F# major = 6, Gb major = -6, C# major = 7, Cb major = -7.
 *
 * Values beyond +/-7 are legitimate diatonic spellings of remote keys (e.g. G# major
 * = 8 sharps, including F##); the readable policy swaps those for an enharmonic key.
 * The same `fifths` value serves both the major key and its relative minor.
 */
final case class KeySignature(tonic: SpelledPitch, mode: Mode, fifths: Int):
  /** Number of sharp/flat symbols actually printed in the signature. */
  def symbolCount: Int = Math.abs(fifths)

  /** Tonic with any octave stripped, for display. */
  def tonicName: String = s"${tonic.letter.canonical}${accString(tonic.alteration)} ${mode.label}"

  override def toString: String = tonicName

  private def accString(a: Int): String = a match
    case 2  => "##"
    case 1  => "#"
    case -1 => "b"
    case -2 => "bb"
    case _  => ""

object KeySignature:
  private def normalizeAlteration(a: Int): Int =
    if a > 2 then a - 12
    else if a < -2 then a + 12
    else a

  /**
   * Circle-of-fifths position of the natural letter: F=-1, C=0, G=1, D=2, ... B=5.
   */
  private def naturalCirclePos(letter: PitchName): Int =
    Math.floorMod(2 * letter.index + 1, 7) - 1

  /**
   * Build a key from a spelled tonic. The fifths count is derived from the *letter
   * and alteration*, not just the pitch class, so C# major (7 sharps) and Db major
   * (5 flats) — the same sounding pitch class — stay distinct. The raw fifths value
   * is kept (never folded), so spelling and signature always agree.
   */
  def fromTonic(tonic: SpelledPitch, mode: Mode): KeySignature =
    // Each sharp/flat on the tonic moves seven places around the circle.
    val majorFifths = naturalCirclePos(tonic.letter) + 7 * tonic.alteration
    val f = mode match
      case Mode.Major => majorFifths
      case Mode.Minor => majorFifths - 3 // relative major is 3 fifths up
    KeySignature(tonic.copy(octave = 0), mode, f)

  /**
   * All standard spellings of the key whose tonic has the given pitch class:
   * usually one entry, two at the sharp/flat seam (F#/Gb, C#/Cb, ...).
   */
  def spellingsFor(pitchClass: Int, mode: Mode): List[KeySignature] =
    val candidates = (-7 to 7).toList.filter: f =>
      val fAdj = mode match
        case Mode.Major => f
        case Mode.Minor => f + 3
      Math.floorMod(fAdj * 7, 12) == pitchClass
    candidates.map: f =>
      val letter = PitchName.fromIndex(Math.floorMod(f * 4, 7))
      val pc = Math.floorMod(f * 7, 12)
      val alt = normalizeAlteration(pc - PitchName.naturalSemis(letter))
      KeySignature(SpelledPitch(letter, alt, 0), mode, f)

  /**
   * Choose the most readable spelling of an enharmonic key pair: fewer symbols in
   * the signature wins; on a tie (6 vs 6) prefer the sharp side, which is the
   * conventional choice in wind-band parts.
   */
  def pickReadable(keys: List[KeySignature]): KeySignature =
    keys.minBy: k =>
      (k.symbolCount, if k.fifths >= 0 then 0 else 1)

  /**
   * Transpose a key by an interval. The diatonic letter mapping of the interval
   * determines the new tonic's letter, so scale degrees keep their identity
   * (F# up a 2nd is G#, not Ab).
   *
   *  - `Diatonic`: keep that strict spelling even if it needs 8+ sharps/flats.
   *  - `Readable` (default): if the strict result needs more than 6 signature
   *    symbols, swap to the most readable enharmonic key (G# major -> Ab major).
   */
  def transpose(
      key: KeySignature,
      interval: Interval,
      policy: SpellingPolicy = SpellingPolicy.Readable
  ): KeySignature =
    // Anchor the tonic at a mid-range octave so interval application never crosses
    // an octave boundary merely because the stored tonic sits at octave 0.
    val moved = interval(key.tonic.copy(octave = 4))
    val diatonic = fromTonic(moved, key.mode)
    policy match
      case SpellingPolicy.Diatonic => diatonic
      case SpellingPolicy.Readable =>
        if Math.abs(diatonic.fifths) <= 6 then diatonic
        else
          val alternatives = spellingsFor(Math.floorMod(moved.midi, 12), key.mode)
          val picked = pickReadable(alternatives)
          picked.copy(tonic = picked.tonic.copy(octave = 0))
