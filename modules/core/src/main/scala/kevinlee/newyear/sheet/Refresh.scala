package kevinlee.newyear.sheet

import cats.Eq
import cats.derived.*
import cats.syntax.all.*

/** When the content of a sheet changes. The movement of a whole sheet is not a change, because the graphics chip moves it. */
enum Refresh derives Eq {

  /** In each frame. */
  case Always

  /** All the time, but slowly, so a new picture after this many seconds is sufficient. */
  case Every(seconds: Double)

  /** Only when this number changes. */
  case When(state: Double)

  /** When this number changes, but the change is so small that a new picture can wait. A change of `far` cannot wait. */
  case Near(state: Double, far: Double)
}

/** Whether a sheet needs a new picture. */
enum Need derives Eq {

  /** The picture is good. */
  case Fine

  /** A new picture is better, but it can wait for a frame with less work. */
  case Soon

  /** The old picture is wrong. */
  case Now
}

/** How a sheet was when somebody drew it. `at` is the time, `place` goes from the units of the sheet to pixels, and `area` is
  * the drawn part in pixels. `whole` tells whether this is the whole sheet, or only the part on the screen.
  */
final case class Drawn(refresh: Refresh, at: Double, place: Affine, area: Area, whole: Boolean) derives Eq

object Refresh {

  /** Never. */
  val Still: Refresh = Refresh.When(0.0)

  /** A picture of this part more or less than the size of now looks as sharp as a new one. */
  private val SharpEnough: Double = 0.015

  /** A picture that is this many times larger than now has jagged lines. */
  private val TooLarge: Double = 1.7

  private def ofContent(before: Drawn, refresh: Refresh, at: Double): Need = (before.refresh, refresh) match {
    case (_, Refresh.Always) => Need.Now
    case (_, Refresh.Every(seconds)) =>
      val age = at - before.at
      if (age < 0.0 || age >= seconds) Need.Soon else Need.Fine
    case (Refresh.When(old), Refresh.When(state)) => if (old === state) Need.Fine else Need.Now
    case (Refresh.Near(old, _), Refresh.Near(state, far)) =>
      val change = math.abs(state - old)
      if (change >= far) Need.Now else if (change > 0.0) Need.Soon else Need.Fine
    case (Refresh.Always | Refresh.Every(_) | Refresh.Near(_, _), Refresh.When(_)) => Need.Now
    case (Refresh.Always | Refresh.Every(_) | Refresh.When(_), Refresh.Near(_, _)) => Need.Now
  }

  private def ofSize(before: Drawn, place: Affine): Need = {
    val k = place.size / before.place.size
    if (k < 1.0 / TooLarge) Need.Now
    else if (math.abs(k - 1.0) > SharpEnough) Need.Soon
    else Need.Fine
  }

  /** `wanted` is the part of the sheet that the picture shows now, in pixels. */
  private def ofArea(before: Drawn, place: Affine, wanted: Area): Need = if (before.whole) Need.Fine
  else
    before.place.inverse.map(place.andThen(_)).fold(Need.Now) { moved =>
      val there = before.area.after(moved)
      if (there.covers(wanted)) Need.Fine else if (there.grown(1.0).covers(wanted)) Need.Soon else Need.Now
    }

  /** Whether the sheet needs a new picture at the time `at`. */
  def need(before: Drawn, refresh: Refresh, at: Double, place: Affine, wanted: Area): Need = {
    val needs = List(ofContent(before, refresh, at), ofSize(before, place), ofArea(before, place, wanted))
    if (needs.contains_(Need.Now)) Need.Now else if (needs.contains_(Need.Soon)) Need.Soon else Need.Fine
  }
}
