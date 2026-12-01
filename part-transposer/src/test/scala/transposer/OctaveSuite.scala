package transposer

class OctaveSuite extends munit.FunSuite:

  def midi(token: String): Int = SpelledPitch.parse(token).toOption.get.midi

  test("phrase already inside range is not moved"):
    val fit = Octave.fitShift(Seq(midi("C5"), midi("G5")), midi("C4"), midi("C6"))
    assertEquals(fit.shift, 0)
    assert(fit.fullyInside)

  test("phrase too high moves down as one block by one octave"):
    val fit = Octave.fitShift(Seq(midi("C7"), midi("G7")), midi("E3"), midi("C7"))
    assertEquals(fit.shift, -12)
    assert(fit.fullyInside)
    assert(fit.moved)

  test("phrase too low moves up as one block until every note fits"):
    // +12 leaves C3=48 below the E3=52 floor, so a full +24 is required.
    val fit = Octave.fitShift(Seq(midi("C2"), midi("G2")), midi("E3"), midi("C6"))
    assertEquals(fit.shift, 24)
    assert(fit.fullyInside)

  test("smallest octave jump that fits is chosen, not a larger one"):
    // C8=108 against ceiling C7=96: -12 lands exactly on the ceiling and suffices.
    val fit = Octave.fitShift(Seq(midi("C8")), midi("E3"), midi("C7"))
    assertEquals(fit.shift, -12)

  test("two-octave jump when one is genuinely not enough"):
    // C8=108 against ceiling Bb6=94: -12 -> 96 still above 94, needs -24.
    val fit = Octave.fitShift(Seq(midi("C8")), midi("E3"), midi("Bb6"))
    assertEquals(fit.shift, -24)
    assert(fit.fullyInside)

  test("phrase wider than the range still picks the least-bad octave and flags it"):
    // range spans a tenth, phrase spans three octaves
    val fit = Octave.fitShift(
      Seq(midi("C4"), midi("C7")),
      midi("C4"),
      midi("E5")
    )
    assert(!fit.fullyInside)
    // every candidate leaves some note out; result is a multiple of 12
    assertEquals(fit.shift % 12, 0)

  test("empty input is a no-op"):
    val fit = Octave.fitShift(Seq.empty, 0, 100)
    assertEquals(fit.shift, 0)
    assert(fit.fullyInside)
