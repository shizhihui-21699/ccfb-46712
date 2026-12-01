package transposer

/**
 * Spelling policy after diatonic transposition.
 *  - `Diatonic`: keep the strict interval result, including doubles.
 *  - `Readable` (default): respell double sharps / double flats to their closest
 *    enharmonic while preserving sounding pitch and octave.
 */
enum SpellingPolicy:
  case Diatonic, Readable

object SpellingPolicy:
  def parse(s: String): SpellingPolicy =
    s.trim.toLowerCase match
      case "diatonic" | "strict" => Diatonic
      case _                     => Readable

/**
 * Note-level spelling services. All routines preserve sounding pitch (MIDI); they
 * only change the letter/alteration pair used on paper.
 */
object Spelling:

  /**
   * Resolve double sharps and double flats into the nearest readable enharmonic.
   * Doubles only arise in remote keys, so respelling a single note keeps the
   * surrounding staff position readable; the interval's diatonic letter mapping has
   * already done its job before this runs.
   */
  def respell(p: SpelledPitch): SpelledPitch =
    if p.alteration == 2 then
      // X## -> next letter natural: C## -> D, F## -> G, B## -> C#(octave up)
      val rawIndex = p.octave * 7 + p.letter.index + 1
      val letter = PitchName.fromIndex(rawIndex)
      val octave = Math.floorDiv(rawIndex, 7)
      val alt = p.midi - ((octave + 1) * 12 + PitchName.naturalSemis(letter))
      SpelledPitch(letter, alt, octave)
    else if p.alteration == -2 then
      // Xbb -> previous letter natural-ish: Dbb -> C, Cb... -> B(octave down)
      val rawIndex = p.octave * 7 + p.letter.index - 1
      val letter = PitchName.fromIndex(rawIndex)
      val octave = Math.floorDiv(rawIndex, 7)
      val alt = p.midi - ((octave + 1) * 12 + PitchName.naturalSemis(letter))
      SpelledPitch(letter, alt, octave)
    else p

  /**
   * Alteration that the key signature imposes on a given letter.
   * In sharp keys the order of sharps is F C G D A E B; in flat keys B E A D G C F.
   */
  def keySignatureAlteration(key: KeySignature, letter: PitchName): Int =
    val order =
      if key.fifths >= 0 then
        List(PitchName.F, PitchName.C, PitchName.G, PitchName.D, PitchName.A, PitchName.E, PitchName.B)
      else
        List(PitchName.B, PitchName.E, PitchName.A, PitchName.D, PitchName.G, PitchName.C, PitchName.F)
    val count = Math.min(Math.abs(key.fifths), 7)
    if order.take(count).contains(letter) then (if key.fifths >= 0 then 1 else -1)
    else 0

  /**
   * The accidental that must actually be printed in front of a note under a key
   * signature. Returns `None` when no symbol is needed (the note's alteration is
   * already supplied by the signature, or both are natural). Otherwise returns the
   * alteration to print: 0 for a natural sign, +/-1 for sharp/flat, +/-2 for doubles.
   *
   * Using the alteration itself (rather than a delta) keeps a natural sign
   * unambiguous whether it cancels a sharp or a flat.
   */
  def explicitAccidental(key: KeySignature, p: SpelledPitch): Option[Int] =
    val inSignature = keySignatureAlteration(key, p.letter)
    if p.alteration == inSignature then None
    else Some(p.alteration)

  /** Apply the configured policy to one transposed note. */
  def polish(p: SpelledPitch, policy: SpellingPolicy): SpelledPitch =
    policy match
      case SpellingPolicy.Diatonic => p
      case SpellingPolicy.Readable => respell(p)

  /**
   * Re-spell a note to fit a target key's letter system after an enharmonic key
   * swap (e.g. G# major -> Ab major). Considers the current spelling and the two
   * neighbouring letters, and keeps the one that needs the smallest printed
   * accidental under the new signature. Sounding pitch is always preserved.
   *
   * Example in Ab major: C# (an explicit sharp) becomes Db (covered by the
   * signature, no symbol at all).
   */
  def enharmonicRespell(p: SpelledPitch, key: KeySignature): SpelledPitch =
    // (letter, octave, alteration) candidates at the current and two neighbouring
    // letters. Alteration is checked before constructing so out-of-range doubles
    // (e.g. a triple flat) never trip SpelledPitch's requirement.
    def rawAt(letterDelta: Int): (PitchName, Int, Int) =
      val raw = p.octave * 7 + p.letter.index + letterDelta
      val letter = PitchName.fromIndex(raw)
      val octave = Math.floorDiv(raw, 7)
      val alt = p.midi - ((octave + 1) * 12 + PitchName.naturalSemis(letter))
      (letter, octave, alt)

    val rawCandidates = List(rawAt(0), rawAt(-1), rawAt(1))
      .filter((_, _, alt) => alt >= -2 && alt <= 2)
    val candidates = rawCandidates.map:
      case (letter, octave, alt) => SpelledPitch(letter, alt, octave)

    // Cost: size of the accidental that must be printed (0 if the signature covers
    // it), then the alteration magnitude itself.
    def cost(c: SpelledPitch): (Int, Int) =
      val printed = explicitAccidental(key, c).fold(0)(Math.abs)
      (printed, Math.abs(c.alteration))

    candidates.minBy(cost)
