package transposer

/** One rendered event in the produced part. */
final case class RenderedEvent(
    kind: String,           // "note" | "rest"
    name: Option[String],   // spelled token, e.g. "F#5"; None for rests
    midi: Option[Int],
    beats: Double,
    explicitAccidental: Option[Int] // -2..2 actually printed before the note; 0 = none
)

/** The complete written part for one instrument. */
final case class Part(
    instrumentId: String,
    instrumentName: String,
    writtenKey: KeySignature,
    octaveShift: Int,
    fullyInRange: Boolean,
    events: List[RenderedEvent],
    warnings: List[String]
)

/** Request-level knobs. */
final case class TransposeOptions(
    spelling: SpellingPolicy = SpellingPolicy.Readable,
    fitOctaves: Boolean = true
)

object TransposeOptions:
  val default: TransposeOptions = TransposeOptions()

/**
 * The transposition engine. Pure functions only; the HTTP layer is a thin shell.
 *
 * Pipeline per instrument:
 *   1. transpose the concert key by the instrument's interval, pick the readable
 *      enharmonic key spelling;
 *   2. move every note by the same interval (diatonic letter mapping, so sharps and
 *      flats come out in the right place);
 *   3. respell double sharps / double flats unless strict diatonic mode is requested;
 *   4. evaluate the whole phrase against the written range and shift it by whole
 *      octaves as one unit if needed.
 */
object Transposer:

  def transpose(
      concertKey: KeySignature,
      events: List[Event],
      instrument: Instrument,
      options: TransposeOptions = TransposeOptions.default
  ): Part =
    // The strict diatonic key shows whether the readable policy performed an
    // enharmonic swap; notes then need to follow the new key's letter system.
    val diatonicKey = KeySignature.transpose(concertKey, instrument.interval, SpellingPolicy.Diatonic)
    val writtenKey = KeySignature.transpose(concertKey, instrument.interval, options.spelling)
    val keySwapped = diatonicKey != writtenKey
    val warnings = List.newBuilder[String]

    val moved: List[Event] = events.map:
      case Event.Rest(b) => Event.Rest(b)
      case Event.Note(p, b) =>
        val raw = instrument.interval(p)
        val spelled =
          if keySwapped && options.spelling == SpellingPolicy.Readable then
            Spelling.enharmonicRespell(raw, writtenKey)
          else Spelling.polish(raw, options.spelling)
        Event.Note(spelled, b)

    val (shifted, fit) =
      if !options.fitOctaves then (moved, OctaveFit(0, 0, 0, fullyInside = true))
      else
        val midis = moved.collect { case Event.Note(p, _) => p.midi }
        val fit = Octave.fitShift(midis, instrument.rangeLow.midi, instrument.rangeHigh.midi)
        val shiftedEvents =
          if fit.moved then
            warnings +=
              s"乐句超出 ${instrument.displayName} 记谱音域，整句移动 ${Math.abs(fit.shift / 12)} 个八度（${if fit.shift < 0 then "向下" else "向上"}）"
            moved.map:
              case Event.Note(p, b) => Event.Note(p.shiftOctave(fit.shift / 12), b)
              case r                => r
          else moved
        (shiftedEvents, fit)

    if !fit.fullyInside then
      warnings += s"乐句跨度超过该乐器音域，已选最近八度，仍有音超出音域，需人工处理"

    val rendered = shifted.map:
      case Event.Rest(b) =>
        RenderedEvent("rest", None, None, b, None)
      case Event.Note(p, b) =>
        RenderedEvent(
          kind = "note",
          name = Some(p.name),
          midi = Some(p.midi),
          beats = b,
          explicitAccidental = Spelling.explicitAccidental(writtenKey, p)
        )

    Part(
      instrumentId = instrument.id,
      instrumentName = instrument.displayName,
      writtenKey = writtenKey,
      octaveShift = fit.shift / 12,
      fullyInRange = fit.fullyInside,
      events = rendered,
      warnings = warnings.result()
    )
