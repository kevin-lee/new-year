package kevinlee.newyear.sheet

import cats.Eq
import cats.derived.*

/** How well the device keeps up. `share` is the part of the full sharpness that the picture has, and it goes down when most
  * of the last frames came late. It does not go up again, because then the picture could change all the time.
  */
final case class Pace(share: Double, frames: Int, late: Int) derives Eq

object Pace {

  val Start: Pace = Pace(1.0, 0, 0)

  /** The frames of 1 decision. */
  val Watched: Int = 30

  val Lowest: Double = 0.5

  private val Less: Double = 0.75

  /** The seconds of a late frame. A phone that saves its battery draws 30 frames in a second, and that is not late. */
  private val Late: Double = 0.04

  extension (pace: Pace) {

    /** `step` is the time since the last frame, in seconds. */
    def next(step: Double): Pace = {
      val frames = pace.frames + 1
      val late   = pace.late + (if (step > Late) 1 else 0)
      if (frames < Watched) Pace(pace.share, frames, late)
      else Pace(if (late * 2 > Watched) math.max(Lowest, pace.share * Less) else pace.share, 0, 0)
    }
  }
}
