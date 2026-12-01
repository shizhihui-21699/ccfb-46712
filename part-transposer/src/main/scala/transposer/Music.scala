package transposer

/** A note or rest with a rhythm value in beats. */
enum Event:
  case Note(pitch: SpelledPitch, beats: Double)
  case Rest(beats: Double)

  def beats: Double

object Event:
  /** Rests carry no pitch and are ignored by range checks but keep their rhythm. */
  def note(token: String, beats: Double): Event =
    Note(SpelledPitch.parse(token).fold(e => throw new IllegalArgumentException(e), identity), beats)

/**
 * Outcome of fitting a written phrase into an instrument's range. The whole phrase
 * is moved together so interval shapes on the stave never get torn apart.
 */
final case class OctaveFit(shift: Int, lowMidi: Int, highMidi: Int, fullyInside: Boolean):
  def moved: Boolean = shift != 0

object Octave:

  /**
   * Choose one octave offset (multiple of 12 semitones) applied to every note so
   * that as much of the phrase as possible sits in [low, high].
   *
   *  - If it already fits, no shift.
   *  - Otherwise move the phrase by the smallest number of octaves that brings the
   *    extreme note just inside the range.
   *  - If the phrase is wider than the range (no single octave can contain it), pick
   *    the octave that minimizes the number of out-of-range notes and report
   *    `fullyInside = false` so the caller can flag it for the arranger.
   */
  def fitShift(midis: Seq[Int], low: Int, high: Int): OctaveFit =
    if midis.isEmpty then return OctaveFit(0, 0, 0, fullyInside = true)
    val lo = midis.min
    val hi = midis.max

    def insideAt(shift: Int): Boolean =
      lo + shift >= low && hi + shift <= high

    if insideAt(0) then OctaveFit(0, lo, hi, fullyInside = true)
    else
      // Rough bounds on how far an octave shift could possibly help: enough to pull
      // either extreme into the range, plus one octave of slack each way.
      val maxDown = Math.ceilDiv(lo - low, 12) + 1
      val maxUp = Math.ceilDiv(high - hi, 12) + 1
      val candidates = (-maxDown to maxUp).map(_ * 12).toList

      def violation(shift: Int): Int =
        midis.count(m => m + shift < low || m + shift > high)

      // Prefer: zero violations, then smallest |octaves|, then downward shifts
      // (wind players would rather read lower than ledger-line high).
      val best = candidates.minBy: s =>
        (violation(s), Math.abs(s / 12), if s < 0 then 0 else 1)
      OctaveFit(best, lo + best, hi + best, violation(best) == 0)
