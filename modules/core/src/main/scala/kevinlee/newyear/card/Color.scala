package kevinlee.newyear.card

import cats.{Eq, Show}

import scala.compiletime.ops.string.Matches

/** A color as `#rrggbb`. The compiler checks each color of the drawing, see [[Color.hex]]. */
opaque type Color = String

object Color {

  given colorEq: Eq[Color]     = Eq.fromUniversalEquals
  given colorShow: Show[Color] = Show.fromToString

  /** A color of the drawing. A text that is not a color does not compile. */
  inline def hex[S <: String & Singleton](s: S)(using Matches[S, "#[0-9a-f]{6}"] =:= true): Color = s

  val White: Color = "#ffffff"

  private def channel(color: Color, index: Int): Int =
    Integer.parseInt(color.substring(1 + index * 2, 3 + index * 2), 16)

  private def twoDigits(value: Int): String = {
    val digits = Integer.toHexString(value)
    if (value < 16) "0" + digits else digits
  }

  /** The color between `a` (0) and `b` (1). */
  def mix(a: Color, b: Color, k: Double): Color = {
    val share                   = Ease.unit(k)
    def between(i: Int): String =
      twoDigits((Ease.lerp(channel(a, i).toDouble, channel(b, i).toDouble, share) + 0.5).toInt)
    "#" + between(0) + between(1) + between(2)
  }

  /** The color at `k` on the way through all `stops`. */
  def ramp(stops: IndexedSeq[Color], k: Double): Color =
    if (stops.sizeIs < 2) stops.headOption.getOrElse(White)
    else {
      val place = Ease.unit(k) * (stops.length - 1).toDouble
      val index = math.min(stops.length - 2, place.toInt)
      mix(stops(index), stops(index + 1), place - index.toDouble)
    }

  extension (color: Color) {
    def css: String = color

    /** The color with an opacity from 0 to 1, for a canvas. */
    def alpha(a: Double): String =
      s"rgba(${channel(color, 0)},${channel(color, 1)},${channel(color, 2)},${Ease.unit(a)})"

    /** The red, the green and the blue part, each from 0 to 255. */
    def channels: (Int, Int, Int) = (channel(color, 0), channel(color, 1), channel(color, 2))
  }
}
