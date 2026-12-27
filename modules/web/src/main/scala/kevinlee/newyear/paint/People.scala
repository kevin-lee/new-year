package kevinlee.newyear.paint

import cats.syntax.all.*
import kevinlee.newyear.card.Color
import kevinlee.newyear.card.Ease.*
import kevinlee.newyear.sheet.Affine

/** What a person wears. `up` is how far the arms go up, from 0 to 1, and `side` is 1 or -1. */
final private[paint] case class Clothes(
  coat: Color,
  hair: Color,
  hat: Option[Color],
  scarf: Option[Color],
  up: Double,
  side: Double,
)

private[paint] object Clothes {
  def dark(color: Color, up: Double): Clothes = Clothes(color, color, none[Color], none[Color], up, 1.0)
}

private[paint] object People {

  /** The 3 points of an arm. `q` is 1 or -1 for the side. */
  private def arm(up: Double, q: Double): List[(Double, Double)] = {
    val a = lerp(0.25, 2.75, up * (if (q > 0.0) 1.0 else 0.88))
    List(
      (q * 1.5, -6.5),
      (q * (1.5 + math.sin(a) * 1.5 + 0.2), -6.5 + math.cos(a) * 1.6),
      (q * (1.5 + math.sin(a) * 2.0), -6.5 + math.cos(a) * 3.2),
    )
  }

  /** Only the arms, for people who move them all the time. The graphics chip draws them. */
  def arms(
    shapes: Shapes,
    place: Affine,
    x: Double,
    y: Double,
    h: Double,
    coat: Color,
    up: Double,
    side: Double
  ): Unit = {
    val m = place.move(x, y).scale(h / 10.0 * side, h / 10.0)
    List(-1.0, 1.0).foreach { q =>
      val points = arm(up, q).map { case (px, py) => (m.x(px, py), m.y(px, py)) }
      points.zip(points.drop(1)).foreach {
        case ((x0, y0), (x1, y1)) => shapes.line(x0, y0, x1, y1, 0.92 * m.size, round = true, coat, 1)
      }
    }
  }

  /** A person seen from behind. `h` is the height. */
  def person(pen: Pen, x: Double, y: Double, h: Double, o: Clothes): Unit = {
    pen.saved {
      pen.c.translate(x, y)
      pen.c.scale(h / 10.0 * o.side, h / 10.0)
      pen.c.lineCap = "round"
      pen.bothSides { q =>
        pen.c.strokeStyle = o.coat.css
        pen.c.lineWidth = 0.92
        pen.c.beginPath()
        arm(o.up, q).zipWithIndex.foreach {
          case ((px, py), i) => if (i === 0) pen.c.moveTo(px, py) else pen.c.lineTo(px, py)
        }
        pen.c.stroke()
      }
    }
    body(pen, x, y, h, o)
  }

  /** A person with no arms. */
  def body(pen: Pen, x: Double, y: Double, h: Double, o: Clothes): Unit = {
    import pen.*
    saved {
      c.translate(x, y)
      c.scale(h / 10.0 * o.side, h / 10.0)
      c.lineCap = "round"
      fill("M-1.5 0L-1.3 -4H1.3L1.5 0H.25L0 -2.6L-.25 0Z", o.coat)
      fill(
        "M-1.9 -2.2C-2.3 -4.6 -2.1 -6.3 -1.4 -7C-.8 -7.5 .8 -7.5 1.4 -7C2.1 -6.3 2.3 -4.6 1.9 -2.2Z",
        o.coat
      )
      disc(0, -8.5, 1.18, o.hair)
      o.hat.foreach { hat =>
        fill("M-1.3 -8.5C-1.4 -10.4 1.4 -10.4 1.3 -8.5Z", hat)
        round(-1.42, -8.75, 2.84, 0.62, 0.3, Color.mix(hat, Color.White, 0.3))
        disc(0, -10.15, 0.42, Color.mix(hat, Color.White, 0.45))
      }
      o.scarf.foreach { scarf =>
        round(-1.25, -7.65, 2.5, 0.8, 0.4, scarf)
        fill("M.3 -7L1.1 -7L1.25 -4.7L.4 -4.6Z", scarf)
      }
    }
  }
}
