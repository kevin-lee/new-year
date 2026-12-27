package kevinlee.newyear.sheet

import cats.Eq
import cats.derived.*

/** A movement of a flat thing: it can move, turn, grow and lean. It has the same 6 numbers as `setTransform` of a canvas:
  * `x' = a * x + c * y + e` and `y' = b * x + d * y + f`.
  */
final case class Affine(a: Double, b: Double, c: Double, d: Double, e: Double, f: Double) derives Eq

object Affine {

  val Identity: Affine = Affine(1, 0, 0, 1, 0, 0)

  def moved(x: Double, y: Double): Affine = Affine(1, 0, 0, 1, x, y)

  def scaled(x: Double, y: Double): Affine = Affine(x, 0, 0, y, 0, 0)

  def turned(angle: Double): Affine =
    Affine(math.cos(angle), math.sin(angle), -math.sin(angle), math.cos(angle), 0, 0)

  extension (m: Affine) {
    def x(px: Double, py: Double): Double = m.a * px + m.c * py + m.e
    def y(px: Double, py: Double): Double = m.b * px + m.d * py + m.f

    /** First `next`, then this one, as with `translate`, `scale` and `rotate` of a canvas. */
    def andThen(next: Affine): Affine = Affine(
      m.a * next.a + m.c * next.b,
      m.b * next.a + m.d * next.b,
      m.a * next.c + m.c * next.d,
      m.b * next.c + m.d * next.d,
      m.a * next.e + m.c * next.f + m.e,
      m.b * next.e + m.d * next.f + m.f,
    )

    def move(x: Double, y: Double): Affine  = m.andThen(moved(x, y))
    def scale(x: Double, y: Double): Affine = m.andThen(scaled(x, y))
    def turn(angle: Double): Affine         = m.andThen(turned(angle))

    private def area: Double = m.a * m.d - m.b * m.c

    /** How many times larger it makes a thing. */
    def size: Double = math.sqrt(math.abs(area))

    /** The way back, or nothing when the thing has no size any more. */
    def inverse: Option[Affine] = {
      val k = area
      Option.when(math.abs(k) > 1e-12)(
        Affine(
          m.d / k,
          -m.b / k,
          -m.c / k,
          m.a / k,
          (m.c * m.f - m.d * m.e) / k,
          (m.b * m.e - m.a * m.f) / k,
        )
      )
    }
  }
}
