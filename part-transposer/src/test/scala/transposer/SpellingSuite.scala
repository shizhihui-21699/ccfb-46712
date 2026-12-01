package transposer

class SpellingSuite extends munit.FunSuite:

  test("double sharps respell to next letter while keeping pitch and octave"):
    val cases = List(
      "C##4" -> "D4",
      "F##4" -> "G4",
      "G##4" -> "A4",
      "B##3" -> "C#4", // B##3 = C4 -> next letter C natural in octave 4
      "E##4" -> "F#4"
    )
    cases.foreach: (in, out) =>
      val p = SpelledPitch.parse(in).toOption.get
      val r = Spelling.respell(p)
      assertEquals(r.name, out, s"respell $in")
      assertEquals(r.midi, p.midi)

  test("double flats respell to previous letter while keeping pitch"):
    val cases = List(
      "Dbb4" -> "C4",
      "Ebb4" -> "D4",
      "Abb4" -> "G4",
      "Cbb4" -> "Bb3", // Cbb4 = Bb3 -> previous letter B flat, octave down
      "Fbb4" -> "Eb4"
    )
    cases.foreach: (in, out) =>
      val p = SpelledPitch.parse(in).toOption.get
      val r = Spelling.respell(p)
      assertEquals(r.name, out, s"respell $in")
      assertEquals(r.midi, p.midi)

  test("single accidentals and naturals are left alone"):
    for t <- List("C4", "F#5", "Gb3", "B#3", "Cb4") do
      val p = SpelledPitch.parse(t).toOption.get
      assertEquals(Spelling.respell(p).name, t)

  test("key signature alteration per letter"):
    val gMajor = KeySignature.fromTonic(SpelledPitch.parse("G0").toOption.get, Mode.Major)
    assertEquals(Spelling.keySignatureAlteration(gMajor, PitchName.F), 1)
    assertEquals(Spelling.keySignatureAlteration(gMajor, PitchName.C), 0)

    val dFlat = KeySignature.fromTonic(SpelledPitch.parse("Db0").toOption.get, Mode.Major)
    assertEquals(Spelling.keySignatureAlteration(dFlat, PitchName.B), -1)
    assertEquals(Spelling.keySignatureAlteration(dFlat, PitchName.E), -1)
    assertEquals(Spelling.keySignatureAlteration(dFlat, PitchName.G), -1)
    assertEquals(Spelling.keySignatureAlteration(dFlat, PitchName.F), 0)

  test("explicit accidental: signature-covered notes print nothing, naturals cancel"):
    val gMajor = KeySignature.fromTonic(SpelledPitch.parse("G0").toOption.get, Mode.Major)
    // F# under one sharp -> no explicit symbol
    assertEquals(
      Spelling.explicitAccidental(gMajor, SpelledPitch.parse("F#4").toOption.get), None)
    // F natural under one sharp -> explicit natural sign (0), not a delta
    assertEquals(
      Spelling.explicitAccidental(gMajor, SpelledPitch.parse("F4").toOption.get), Some(0))
    // F## -> an extra sharp is printed
    assertEquals(
      Spelling.explicitAccidental(gMajor, SpelledPitch.parse("F##4").toOption.get), Some(2))

    val dFlat = KeySignature.fromTonic(SpelledPitch.parse("Db0").toOption.get, Mode.Major)
    // B natural cancelling the Bb in the signature is also a natural sign (0),
    // never mislabelled as a sharp.
    assertEquals(
      Spelling.explicitAccidental(dFlat, SpelledPitch.parse("B4").toOption.get), Some(0))
    // A plain natural letter not touched by the signature needs nothing.
    assertEquals(
      Spelling.explicitAccidental(dFlat, SpelledPitch.parse("F4").toOption.get), None)

  test("enharmonic respell follows the target key's letter system"):
    val abMajor = KeySignature.fromTonic(SpelledPitch.parse("Ab0").toOption.get, Mode.Major)
    // C# under Ab major -> Db (signature-covered), same pitch
    val cSharp = SpelledPitch.parse("C#5").toOption.get
    val r = Spelling.enharmonicRespell(cSharp, abMajor)
    assertEquals(r.name, "Db5")
    assertEquals(r.midi, cSharp.midi)
    assertEquals(Spelling.explicitAccidental(abMajor, r), None)
    // A note already idiomatic in the key is left untouched.
    val aFlat = SpelledPitch.parse("Ab5").toOption.get
    assertEquals(Spelling.enharmonicRespell(aFlat, abMajor).name, "Ab5")

    // Reverse direction: in F# major, Db becomes C#.
    val fsMajor = KeySignature.fromTonic(SpelledPitch.parse("F#0").toOption.get, Mode.Major)
    val dFlatNote = SpelledPitch.parse("Db5").toOption.get
    val r2 = Spelling.enharmonicRespell(dFlatNote, fsMajor)
    assertEquals(r2.name, "C#5")
    assertEquals(r2.midi, dFlatNote.midi)

