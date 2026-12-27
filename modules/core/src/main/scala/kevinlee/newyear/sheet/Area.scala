package kevinlee.newyear.sheet

import cats.Eq
import cats.derived.*

/** A rectangle with straight sides. */
final case class Area(left: Double, top: Double, right: Double, bottom: Double) derives Eq

object Area {

  extension (area: Area) {
    def width: Double    = area.right - area.left
    def height: Double   = area.bottom - area.top
    def isEmpty: Boolean = area.width <= 0.0 || area.height <= 0.0

    def grown(by: Double): Area = Area(area.left - by, area.top - by, area.right + by, area.bottom + by)

    /** The part that both areas have. It can be empty. */
    def common(other: Area): Area = Area(
      math.max(area.left, other.left),
      math.max(area.top, other.top),
      math.min(area.right, other.right),
      math.min(area.bottom, other.bottom),
    )

    def covers(other: Area): Boolean =
      other.isEmpty ||
        (area.left <= other.left && area.top <= other.top && area.right >= other.right && area.bottom >= other.bottom)

    /** The smallest area around this one after the movement `m`. */
    def after(m: Affine): Area = {
      val corners = List(
        (area.left, area.top),
        (area.right, area.top),
        (area.left, area.bottom),
        (area.right, area.bottom),
      )
      val xs      = corners.map { case (x, y) => m.x(x, y) }
      val ys      = corners.map { case (x, y) => m.y(x, y) }
      Area(xs.min, ys.min, xs.max, ys.max)
    }
  }
}
