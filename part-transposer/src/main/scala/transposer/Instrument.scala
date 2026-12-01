package transposer

/**
 * A transposing instrument.
 *
 * @param id          stable identifier used in the JSON API
 * @param displayName Chinese label for the demo UI
 * @param interval    interval from a concert pitch to the pitch the player reads:
 *                    a Bb clarinet reads M2 above concert, an F horn P5 above,
 *                    an Eb alto sax M6 above, a Bb trumpet M2 above ...
 * @param rangeLow    lowest written pitch the player is expected to read
 * @param rangeHigh   highest written pitch the player is expected to read
 *
 * Ranges are deliberately conservative "practical" written ranges covering normal
 * band writing; they can be tightened per orchestra in the registry data.
 */
final case class Instrument(
    id: String,
    displayName: String,
    interval: Interval,
    rangeLow: SpelledPitch,
    rangeHigh: SpelledPitch
):
  def contains(p: SpelledPitch): Boolean =
    p.midi >= rangeLow.midi && p.midi <= rangeHigh.midi

object Instrument:
  private def p(token: String): SpelledPitch =
    SpelledPitch.parse(token).fold(e => throw new IllegalStateException(e), identity)

  private def iv(token: String): Interval =
    Interval.parse(token).fold(e => throw new IllegalStateException(e), identity)

  /**
   * Registry of the standard wind-band transposing voices. Written ranges follow
   * common orchestration references (Rimsky-Korsakov / Adler), rounded to practical
   * band limits.
   */
  val all: List[Instrument] = List(
    Instrument("piccolo", "短笛 (C, 实际高八度)", iv("P8"), p("D4"), p("C8")),
    Instrument("flute", "长笛 (C)", iv("P1"), p("C4"), p("D7")),
    Instrument("oboe", "双簧管 (C)", iv("P1"), p("Bb3"), p("G6")),
    Instrument("bassoon", "大管 (C)", iv("P1"), p("Bb1"), p("Eb5")),
    Instrument("clarinet-bb", "单簧管 (Bb)", iv("M2"), p("E3"), p("C7")),
    Instrument("clarinet-a", "单簧管 (A)", iv("m3"), p("C#3"), p("A6")),
    Instrument("bass-clarinet-bb", "低音单簧管 (Bb, 记谱高大九度)", iv("M9"), p("E3"), p("C6")),
    Instrument("alto-sax-eb", "中音萨克斯 (Eb)", iv("M6"), p("Db3"), p("A5")),
    Instrument("tenor-sax-bb", "次中音萨克斯 (Bb, 记谱高大九度)", iv("M9"), p("Bb2"), p("F#5")),
    Instrument("baritone-sax-eb", "上低音萨克斯 (Eb, 记谱高大十三度)", iv("M13"), p("C3"), p("A5")),
    Instrument("trumpet-bb", "小号 (Bb)", iv("M2"), p("F#3"), p("D6")),
    Instrument("horn-f", "圆号 (F)", iv("P5"), p("B2"), p("F6")),
    Instrument("trombone", "长号 (C)", iv("P1"), p("E2"), p("Bb5")),
    Instrument("tuba", "大号 (C)", iv("P1"), p("D1"), p("G4")),
    Instrument("english-horn-f", "英国管 (F)", iv("P5"), p("B3"), p("A6")),
    Instrument("contrabassoon", "低音大管 (C, 记谱高八度)", iv("P8"), p("Bb1"), p("Eb5"))
  )

  private val byId: Map[String, Instrument] = all.map(i => i.id -> i).toMap

  def find(id: String): Option[Instrument] = byId.get(id.trim.toLowerCase)
