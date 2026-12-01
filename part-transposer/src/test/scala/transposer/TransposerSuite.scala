package transposer

class TransposerSuite extends munit.FunSuite:

  private val clarinet = Instrument.find("clarinet-bb").get
  private val horn = Instrument.find("horn-f").get
  private val altoSax = Instrument.find("alto-sax-eb").get
  private val cMajor = KeySignature.fromTonic(SpelledPitch.parse("C0").toOption.get, Mode.Major)

  private def note(token: String, beats: Double = 1.0) =
    Event.Note(SpelledPitch.parse(token).toOption.get, beats)

  test("Bb clarinet: C major scale reads D major, a M2 up"):
    val concert = List("C4", "D4", "E4", "F4", "G4", "A4", "B4", "C5").map(note(_))
    val part = Transposer.transpose(cMajor, concert, clarinet)
    assertEquals(part.writtenKey.fifths, 2)
    val names = part.events.flatMap(_.name)
    assertEquals(names, List("D4", "E4", "F#4", "G4", "A4", "B4", "C#5", "D5"))
    // F# and C# are covered by the D major signature -> no printed accidentals
    assert(part.events.flatMap(_.explicitAccidental).isEmpty)

  test("sounding pitch is preserved through transposition"):
    val concert = List(note("C#4"), note("Gb5"), note("A3"), note("Dbb4"))
    val part = Transposer.transpose(cMajor, concert, clarinet)
    val writtenMidis = part.events.flatMap(_.midi)
    // Bb clarinet written sounds a M2 lower, so written MIDI = concert + 2
    assertEquals(writtenMidis, concert.collect { case Event.Note(p, _) => p.midi + 2 })

  test("F horn: C major reads G major with P5 up, spellings follow the key"):
    val concert = List(note("C4"), note("E4"), note("G4"))
    val part = Transposer.transpose(cMajor, concert, horn)
    assertEquals(part.writtenKey.fifths, 1)
    assertEquals(part.events.flatMap(_.name), List("G4", "B4", "D5"))

  test("Eb alto sax: C major reads A major (M6 up = 9 semitones)"):
    val concert = List(note("C4"))
    val part = Transposer.transpose(cMajor, concert, altoSax)
    assertEquals(part.writtenKey.tonicName, "A major")
    assertEquals(part.events.flatMap(_.name), List("A4"))
    assertEquals(part.events.flatMap(_.midi), List(60 + 9))

  test("chromatic sharp/flat choice: concert F# is written G# on Bb clarinet, not Ab"):
    // D major written key: the raised 4th degree must keep the G letter with a sharp.
    val fsConcert = List(note("F#4"))
    val part = Transposer.transpose(cMajor, fsConcert, clarinet)
    assertEquals(part.events.flatMap(_.name), List("G#4"))

  test("double sharp in a remote sharp key is respelled and key switches to Ab major"):
    // F# major concert, Bb clarinet: strict result is G# major (8 sharps). The
    // readable policy swaps the key to Ab major (4 flats) and re-spells every note
    // into the flat letter system.
    val fsMajor = KeySignature.fromTonic(SpelledPitch.parse("F#0").toOption.get, Mode.Major)
    val phrase = List(note("C##5"), note("F##5"), note("B4"))
    val part = Transposer.transpose(fsMajor, phrase, clarinet)
    assertEquals(part.writtenKey.tonicName, "Ab major")
    assertEquals(part.writtenKey.fifths, -4)
    // Strict spellings would be D##5, G##5, C#5; after key-aware respelling:
    // E5, A5, Db5 — and Db is covered by the signature so no accidental is printed.
    assertEquals(part.events.flatMap(_.name), List("E5", "A5", "Db5"))
    val dbEvent = part.events(2)
    assertEquals(dbEvent.name, Some("Db5"))
    assertEquals(dbEvent.explicitAccidental, None) // signature already flats the D
    // sounding pitch preserved: each written note is exactly concert + M2
    val expectedMidis = phrase.collect { case Event.Note(p, _) => p.midi + 2 }
    assertEquals(part.events.flatMap(_.midi), expectedMidis)

  test("strict diatonic policy keeps G# major and the double sharp"):
    val fsMajor = KeySignature.fromTonic(SpelledPitch.parse("F#0").toOption.get, Mode.Major)
    val part = Transposer.transpose(
      fsMajor, List(note("C##5")), clarinet,
      TransposeOptions(SpellingPolicy.Diatonic))
    assertEquals(part.writtenKey.tonicName, "G# major")
    assertEquals(part.writtenKey.fifths, 8)
    assertEquals(part.events.flatMap(_.name), List("D##5"))

  test("double flat in a remote flat key is respelled readably"):
    // Gb major concert -> Ab major written. Concert Fbb (= Eb) maps diatonically to Gbb.
    val gbMajor = KeySignature.fromTonic(SpelledPitch.parse("Gb0").toOption.get, Mode.Major)
    val part = Transposer.transpose(gbMajor, List(note("Fbb4")), clarinet)
    // Gbb4 sounds F4, respells to F4
    assertEquals(part.events.flatMap(_.name), List("F4"))
    assertEquals(part.events.flatMap(_.midi), List(SpelledPitch.parse("F4").toOption.get.midi))

  test("out-of-range phrase shifts the whole phrase one octave and warns"):
    // Clarinet written top is C7; give concert pitches that land above it after M2.
    val high = List(note("B6"), note("D7")) // written C#7, E7 -> both above C7
    val part = Transposer.transpose(cMajor, high, clarinet)
    assertEquals(part.octaveShift, -1)
    assert(!part.fullyInRange || part.warnings.nonEmpty)
    assert(part.warnings.exists(_.contains("八度")))
    // interval shape preserved: still a minor 3rd apart
    val m = part.events.flatMap(_.midi)
    assertEquals(m(1) - m.head, 3)

  test("rests survive transposition and range fitting"):
    val events = List(note("C4"), Event.Rest(2.0), note("E4"))
    val part = Transposer.transpose(cMajor, events, clarinet)
    assertEquals(part.events.map(_.kind), List("note", "rest", "note"))
    assertEquals(part.events(1).beats, 2.0)

  test("explicit naturals are reported when cancelling the key signature"):
    // D major written: F natural requires a natural sign.
    // Concert Eb4 -> written F natural (Eb + M2 = F), pitch class 5 = F natural.
    val part = Transposer.transpose(cMajor, List(note("Eb4")), clarinet)
    val ev = part.events.head
    assertEquals(ev.name, Some("F4"))
    assertEquals(ev.explicitAccidental, Some(0)) // natural sign cancelling F#
