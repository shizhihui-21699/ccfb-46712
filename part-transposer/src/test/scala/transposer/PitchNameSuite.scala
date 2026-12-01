package transposer

class PitchNameSuite extends munit.FunSuite:

  test("MIDI numbers for naturals, accidentals and doubles"):
    assertEquals(SpelledPitch.parse("C4").map(_.midi), Right(60))
    assertEquals(SpelledPitch.parse("A4").map(_.midi), Right(69))
    assertEquals(SpelledPitch.parse("C#4").map(_.midi), Right(61))
    assertEquals(SpelledPitch.parse("Db4").map(_.midi), Right(61))
    assertEquals(SpelledPitch.parse("C##4").map(_.midi), Right(62))
    assertEquals(SpelledPitch.parse("Dbb4").map(_.midi), Right(60))
    assertEquals(SpelledPitch.parse("B3").map(_.midi), Right(59))
    assertEquals(SpelledPitch.parse("Cb4").map(_.midi), Right(59))
    assertEquals(SpelledPitch.parse("B#3").map(_.midi), Right(60))
    assertEquals(SpelledPitch.parse("C0").map(_.midi), Right(12))

  test("round-trip canonical names"):
    for token <- List("C4", "F#5", "Gb3", "C##6", "Dbb4", "B#2", "Cb7") do
      val parsed = SpelledPitch.parse(token).toOption.get
      assertEquals(parsed.name, token)

  test("reject malformed tokens"):
    assert(SpelledPitch.parse("H4").isLeft)
    assert(SpelledPitch.parse("C").isLeft)
    assert(SpelledPitch.parse("C###4").isLeft)

  test("octave shift preserves spelling and moves by 12 semitones"):
    val p = SpelledPitch.parse("F#4").toOption.get
    assertEquals(p.shiftOctave(1).name, "F#5")
    assertEquals(p.shiftOctave(1).midi, p.midi + 12)
    assertEquals(p.shiftOctave(-2).midi, p.midi - 24)
