package transposer

import transposer.json.Json
import transposer.json.Json.*

/**
 * Wire protocol.
 *
 * Request:
 * {
 *   "key":  { "tonic": "C", "mode": "major" },   // concert-pitch key
 *   "events": [
 *     { "type": "note", "pitch": "D#4", "beats": 1 },
 *     { "type": "rest", "beats": 1 },
 *     { "type": "note", "pitch": "Gb5", "beats": 0.5 }
 *   ],
 *   "instruments": ["clarinet-bb","horn-f"],    // optional; absent = all
 *   "spelling": "readable",                      // readable (default) | diatonic
 *   "fitOctaves": true
 * }
 *
 * Pitch tokens: letter + optional accidental (#, ##, b, bb) + scientific octave,
 * e.g. C4, F#5, Gb3, C##6, Dbb4. Rests have no pitch.
 */
object Protocol:

  final case class Request(
      concertKey: KeySignature,
      events: List[Event],
      instruments: List[Instrument],
      options: TransposeOptions
  )

  def decodeRequest(body: String): Either[String, Request] =
    Json.parse(body).flatMap:
      case o: Json.Obj => decodeObj(o)
      case _           => Left("request body must be a JSON object")

  private def decodeObj(o: Json.Obj): Either[String, Request] =
    for
      key <- o.obj("key").toRight("missing 'key' object").flatMap(decodeKey)
      rawEvents <- o.arr("events").toRight("missing 'events' array")
      events <- decodeEvents(rawEvents)
      _ <- if events.isEmpty then Left("'events' must contain at least one entry") else Right(())
      instruments <- resolveInstruments(o.arr("instruments"))
      spelling = o.str("spelling").map(SpellingPolicy.parse).getOrElse(SpellingPolicy.Readable)
      fit = o.bool("fitOctaves").getOrElse(true)
    yield Request(key, events, instruments, TransposeOptions(spelling, fit))

  private def decodeKey(o: Json.Obj): Either[String, KeySignature] =
    for
      tonicToken <- o.str("tonic").toRight("key.tonic is required, e.g. \"C\" or \"F#\"")
      modeText <- o.str("mode").toRight("key.mode is required: major | minor")
      mode <- Mode.parse(modeText).toRight(s"unknown key mode '$modeText'")
      tonic <- SpelledPitch.parse(normalizeTonic(tonicToken))
    yield KeySignature.fromTonic(tonic, mode)

  // Key tonics come without octave in the API; normalize to octave 0.
  private def normalizeTonic(token: String): String =
    if token.exists(_.isDigit) then token else s"${token}0"

  private def decodeEvents(items: List[Json]): Either[String, List[Event]] =
    val acc = List.newBuilder[Event]
    var error: Option[String] = None
    items.takeWhile(_ => error.isEmpty).foreach:
      case o: Json.Obj =>
        val kind = o.str("type").getOrElse("note")
        val beats = o.num("beats").getOrElse(1.0)
        if beats <= 0 then error = Some(s"beats must be positive, got $beats")
        else kind match
          case "rest" => acc += Event.Rest(beats)
          case "note" =>
            o.str("pitch") match
              case Some(token) =>
                SpelledPitch.parse(token) match
                  case Right(p) => acc += Event.Note(p, beats)
                  case Left(e)  => error = Some(e)
              case None => error = Some("note event missing 'pitch', e.g. \"F#5\"")
          case other => error = Some(s"unknown event type '$other'")
      case _ => error = Some("each event must be a JSON object")
    error.toLeft(acc.result())

  private def resolveInstruments(maybeArr: Option[List[Json]]): Either[String, List[Instrument]] =
    maybeArr match
      case None => Right(Instrument.all)
      case Some(items) =>
        val ids = items.collect { case Json.Str(id) => id }
        if ids.size != items.size then Left("instruments must be an array of string ids")
        else
          val unknown = ids.filter(id => Instrument.find(id).isEmpty)
          if unknown.nonEmpty then Left(s"unknown instrument id(s): ${unknown.mkString(", ")}")
          else Right(ids.map(id => Instrument.find(id).get))

  // ---------- responses ----------

  def encodeError(message: String): String =
    Json.write(Json.obj("error" -> Json.str(message)))

  def encodeParts(parts: List[Part], req: Request): String =
    Json.write(
      Json.obj(
        "concertKey" -> encodeKey(req.concertKey),
        "parts" -> Json.arr(parts.map(encodePart)*)
      )
    )

  private def encodeKey(k: KeySignature): Json =
    Json.obj(
      "tonic" -> Json.str(k.tonic.letter.canonical + acc(k.tonic.alteration)),
      "mode" -> Json.str(k.mode.label),
      "fifths" -> Json.int(k.fifths),
      "symbolCount" -> Json.int(k.symbolCount),
      "name" -> Json.str(k.tonicName)
    )

  private def encodePart(p: Part): Json =
    Json.obj(
      "instrumentId" -> Json.str(p.instrumentId),
      "instrumentName" -> Json.str(p.instrumentName),
      "writtenKey" -> encodeKey(p.writtenKey),
      "octaveShift" -> Json.int(p.octaveShift),
      "fullyInRange" -> Json.bool(p.fullyInRange),
      "warnings" -> Json.arr(p.warnings.map(Json.str)*),
      "events" -> Json.arr(p.events.map(encodeEvent)*)
    )

  private def encodeEvent(e: RenderedEvent): Json =
    val base = List(
      "type" -> Json.str(e.kind),
      "beats" -> Json.num(e.beats)
    )
    val withPitch = e.name match
      case Some(name) =>
        base ++ List(
          "pitch" -> Json.str(name),
          "midi" -> Json.int(e.midi.getOrElse(0)),
          // null/absent field = no symbol needed; otherwise the accidental to print.
          "printedAccidental" -> e.explicitAccidental.fold[Json](Json.Null)(a => Json.int(a)),
          "printedAccidentalSymbol" ->
            e.explicitAccidental.fold[Json](Json.Null): a =>
              Json.str(if a == 0 then "natural" else acc(a))
        )
      case None => base
    Json.Obj(withPitch)

  private def acc(a: Int): String = a match
    case 2  => "##"
    case 1  => "#"
    case -1 => "b"
    case -2 => "bb"
    case _  => ""

  def encodeInstrumentList(): String =
    Json.write(
      Json.arr(
        Instrument.all.map: i =>
          val q = i.interval.quality match
            case IntervalQuality.Diminished => "d"
            case IntervalQuality.Minor      => "m"
            case IntervalQuality.Major      => "M"
            case IntervalQuality.Perfect    => "P"
            case IntervalQuality.Augmented  => "A"
          val dir = i.interval.direction match
            case Direction.Up   => "up"
            case Direction.Down => "down"
          Json.obj(
            "id" -> Json.str(i.id),
            "name" -> Json.str(i.displayName),
            "transposition" -> Json.str(s"$q${i.interval.degree} $dir"),
            "writtenRange" -> Json.str(s"${i.rangeLow.name} - ${i.rangeHigh.name}")
          )
      *)
    )
