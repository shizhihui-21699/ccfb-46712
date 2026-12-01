package transposer

class IntervalSuite extends munit.FunSuite:

  test("natural interval semitones"):
    assertEquals(Interval.naturalSemitones(1), 0)
    assertEquals(Interval.naturalSemitones(2), 2)
    assertEquals(Interval.naturalSemitones(3), 4)
    assertEquals(Interval.naturalSemitones(4), 5)
    assertEquals(Interval.naturalSemitones(5), 7)
    assertEquals(Interval.naturalSemitones(8), 12)
    assertEquals(Interval.naturalSemitones(9), 14)

  test("interval semitone counts by quality"):
    def semi(t: String) = Interval.parse(t).toOption.get.semitones
    assertEquals(semi("P1"), 0)
    assertEquals(semi("m2"), 1)
    assertEquals(semi("M2"), 2)
    assertEquals(semi("A2"), 3)
    assertEquals(semi("d3"), 2)
    assertEquals(semi("m3"), 3)
    assertEquals(semi("M3"), 4)
    assertEquals(semi("P4"), 5)
    assertEquals(semi("A4"), 6)
    assertEquals(semi("d5"), 6)
    assertEquals(semi("P5"), 7)
    assertEquals(semi("A5"), 8)
    assertEquals(semi("m6"), 8)
    assertEquals(semi("M6"), 9)
    assertEquals(semi("M9"), 14)
    assertEquals(semi("M13"), 21)

  test("diatonic application preserves letter-based spelling, not just pitch"):
    val c4 = SpelledPitch.parse("C4").toOption.get
    // augmented 2nd and minor 3rd are the same 3 semitones but spell differently
    assertEquals(Interval.parse("A2").toOption.get(c4).name, "D#4")
    assertEquals(Interval.parse("m3").toOption.get(c4).name, "Eb4")
    // tritone spellings stay on their own letters
    assertEquals(Interval.parse("A4").toOption.get(c4).name, "F#4")
    assertEquals(Interval.parse("d5").toOption.get(c4).name, "Gb4")

  test("downward intervals"):
    val a4 = SpelledPitch.parse("A4").toOption.get
    val m3down = Interval.parse("m3 down").toOption.get
    assertEquals(m3down(a4).name, "F#4") // A down a minor 3rd -> F#
    val minus = Interval.parse("-M2").toOption.get
    assertEquals(minus(SpelledPitch.parse("D4").toOption.get).name, "C4")

  test("octave crossing keeps correct octave numbers"):
    val b3 = SpelledPitch.parse("B3").toOption.get
    assertEquals(Interval.parse("m2").toOption.get(b3).name, "C4")
    val c4 = SpelledPitch.parse("C4").toOption.get
    assertEquals(Interval.parse("-m2").toOption.get(c4).name, "B3")

  test("parse rejects nonsense"):
    assert(Interval.parse("Z5").isLeft)
    assert(Interval.parse("M0").isLeft)
    assert(Interval.parse("M").isLeft)
