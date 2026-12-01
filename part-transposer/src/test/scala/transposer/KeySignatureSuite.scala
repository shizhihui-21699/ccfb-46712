package transposer

class KeySignatureSuite extends munit.FunSuite:

  test("fifths for major keys"):
    def f(tonic: String) =
      KeySignature.fromTonic(SpelledPitch.parse(tonic + "0").toOption.get, Mode.Major).fifths
    assertEquals(f("C"), 0)
    assertEquals(f("G"), 1)
    assertEquals(f("D"), 2)
    assertEquals(f("A"), 3)
    assertEquals(f("F"), -1)
    assertEquals(f("Bb"), -2)
    assertEquals(f("Eb"), -3)
    assertEquals(f("Gb"), -6)
    assertEquals(f("F#"), 6)
    assertEquals(f("Cb"), -7)
    assertEquals(f("C#"), 7)

  test("relative minor shares the major signature"):
    val aMinor = KeySignature.fromTonic(SpelledPitch.parse("A0").toOption.get, Mode.Minor)
    assertEquals(aMinor.fifths, 0)
    val eMinor = KeySignature.fromTonic(SpelledPitch.parse("E0").toOption.get, Mode.Minor)
    assertEquals(eMinor.fifths, 1)
    val dMinor = KeySignature.fromTonic(SpelledPitch.parse("D0").toOption.get, Mode.Minor)
    assertEquals(dMinor.fifths, -1)

  test("transpose C major by M2 -> D major (Bb instruments)"):
    val cMaj = KeySignature.fromTonic(SpelledPitch.parse("C0").toOption.get, Mode.Major)
    val k = KeySignature.transpose(cMaj, Interval.parse("M2").toOption.get)
    assertEquals(k.tonic.letter, PitchName.D)
    assertEquals(k.tonic.alteration, 0)
    assertEquals(k.fifths, 2)

  test("F# major by M2: readable policy swaps 8-sharp G# for 4-flat Ab"):
    val fs = KeySignature.fromTonic(SpelledPitch.parse("F#0").toOption.get, Mode.Major)
    val k = KeySignature.transpose(fs, Interval.parse("M2").toOption.get, SpellingPolicy.Readable)
    assertEquals(k.tonic.letter, PitchName.A)
    assertEquals(k.tonic.alteration, -1)
    assertEquals(k.fifths, -4)
    assertEquals(k.symbolCount, 4)

  test("F# major by M2: diatonic policy keeps the strict G# with 8 sharps"):
    val fs = KeySignature.fromTonic(SpelledPitch.parse("F#0").toOption.get, Mode.Major)
    val k = KeySignature.transpose(fs, Interval.parse("M2").toOption.get, SpellingPolicy.Diatonic)
    assertEquals(k.tonic.letter, PitchName.G)
    assertEquals(k.tonic.alteration, 1)
    assertEquals(k.fifths, 8)
    // tonic spelling and signature agree
    assertEquals(KeySignature.fromTonic(k.tonic, Mode.Major).fifths, k.fifths)

  test("Gb major by M2 picks Ab major over G# (fewer symbols)"):
    val gb = KeySignature.fromTonic(SpelledPitch.parse("Gb0").toOption.get, Mode.Major)
    val k = KeySignature.transpose(gb, Interval.parse("M2").toOption.get)
    assertEquals(k.tonic.letter, PitchName.A)
    assertEquals(k.tonic.alteration, -1)
    assertEquals(k.symbolCount, 4)

  test("enharmonic tie at 6 vs 6 prefers the sharp spelling"):
    val keys = KeySignature.spellingsFor(6, Mode.Major) // F# / Gb
    assertEquals(keys.size, 2)
    val picked = KeySignature.pickReadable(keys)
    assertEquals(picked.tonic.letter, PitchName.F)
    assertEquals(picked.tonic.alteration, 1)

  test("minor key transposition stays minor"):
    val aMin = KeySignature.fromTonic(SpelledPitch.parse("A0").toOption.get, Mode.Minor)
    val k = KeySignature.transpose(aMin, Interval.parse("M2").toOption.get)
    assertEquals(k.mode, Mode.Minor)
    assertEquals(k.tonic.letter, PitchName.B)
    assertEquals(k.fifths, 2) // B minor = 2 sharps