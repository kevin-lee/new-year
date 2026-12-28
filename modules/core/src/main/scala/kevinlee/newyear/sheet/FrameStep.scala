package kevinlee.newyear.sheet

/** How far 1 frame moves the card. */
object FrameStep {

  /** The most seconds of 1 frame. After a longer break of the browser, or a slow frame, the card continues from where it was
    * and does not jump over a part. A device with fewer than 10 frames in a second plays the card slower.
    */
  val Longest: Double = 0.1

  /** The seconds between 2 frames. `last` and `now` are in milliseconds. */
  def between(last: Double, now: Double): Double = math.min(Longest, math.max(0.0, (now - last) / 1000.0))
}
