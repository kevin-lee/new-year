package kevinlee.newyear.paint

import cats.syntax.all.*
import kevinlee.newyear.card.*
import kevinlee.newyear.card.Color.{hex, mix}
import kevinlee.newyear.card.Ease.*
import kevinlee.newyear.card.Fireworks.hash

import scala.scalajs.js

/** The real light: sparks that burn, slow down in the air, fall and go out, the sun, and the light on the water. The sun
  * and the fireworks have no rays anywhere.
  */
final private[paint] class Light(pen: Pen) {

  /** How fast a soft light falls to its edge. */
  private val Fall: Double = 2.4

  /** Small sparks with 4 colors by brightness. */
  final private class Embers(cool: Color, hot: Color) {
    private val colors = Vector.tabulate(4)(i => mix(cool, hot, i / 3.0))

    def add(s: Shapes, x: Double, y: Double, r: Double, a: Double): Unit =
      if (a > 0.03) {
        val i = math.min(3, (a * 4.0).toInt)
        s.disc(x, y, r, colors(i), 0.3 + i * 0.23)
      } else ()
  }

  /** A star that still burns. `life` is the part of its life that is over, and `trail` has its places, the newest first. */
  final private class Burning(val star: Star, val index: Int, val life: Double, val trail: js.Array[Double])

  /** The points of the trail of a star, `points` times `step` seconds back. It starts at the middle of the firework. */
  private def trailOf(kind: ShellKind, star: Star, d: Double, points: Int, step: Double): js.Array[Double] = {
    val places = js.Array[Double]()
    (0 to points).foreach { j =>
      val w = d - j * step
      if (w >= 0.0) {
        val (x, y) = Fireworks.flight(kind, star, w)
        val _      = places.push(x, y)
      } else if (d - (j - 1) * step > 0.0) {
        val _ = places.push(0.0, 0.0)
      } else ()
    }
    places
  }

  /** The firework `d` seconds after its burst. `size` is its radius, and `u` is the size of a spark. */
  def burst(shapes: Shapes, s: Shell, d: Double, x: Double, y: Double, size: Double, amb: Double, u: Double): Unit = {
    val kind  = s.kind
    val tick  = (amb * 26.0).toInt
    val pop   = lerp(0.12, 0.32, seg(d, 0.0, 0.14)) * size
    shapes.soft(x, y, pop, pop, mix(s.color, hex("#fff1d0"), 0.5), 0.9 * math.exp(-d * 9.0), 1.8)
    shapes.soft(x, y, size * 1.5, size * 1.5, s.color, 0.26 * math.min(1.0, d / 0.08) * math.exp(-d * 1.7), Fall)
    smoke(shapes, s, d, x, y, size)
    val long  = kind.trail > 0.3
    val count = if (long) 7 else 4
    val live  = s.stars.zipWithIndex.flatMap {
      case (star, i) =>
        val life = d / (kind.life * (0.74 + 0.26 * star.chance))
        Option.when(life < 1.0)(new Burning(star, i, life, trailOf(kind, star, d, count, kind.trail / count)))
    }
    val fade  = 1.0 - seg(d / kind.life, 0.5, 1.0)
    val white = seg(d, 0.0, 0.2)
    trails(shapes, s, d, live, x, y, size, u, count, fade, white, tick)
    heads(shapes, s, d, live, x, y, size, u, fade, white, tick)
    if (kind.embers > 0) embersOf(shapes, s, d, live, x, y, size, u, fade, tick) else ()
  }

  private def smoke(shapes: Shapes, s: Shell, d: Double, x: Double, y: Double, size: Double): Unit =
    (0 until 5).foreach { i =>
      val a = hash(s.id * 9 + i) * Tau
      val e = size * (0.2 + hash(s.id * 7 + i) * 0.45)
      val q = seg(d, 0.25, s.kind.life)
      shapes.soft(
        x + math.cos(a) * e + q * size * 0.16,
        y + math.sin(a) * e * 0.8 + q * size * 0.1,
        size * (0.42 + q * 0.3),
        size * (0.36 + q * 0.26),
        mix(s.color, hex("#8a7ac0"), 0.3 + 0.5 * q),
        0.075 * math.min(1.0, d * 3.0) * (1.0 - q),
        1.6,
      )
    }

  /** The trails: bright near the star, dark and red at the tail. */
  private def trails(
    shapes: Shapes,
    s: Shell,
    d: Double,
    live: Vector[Burning],
    x: Double,
    y: Double,
    size: Double,
    u: Double,
    count: Int,
    fade: Double,
    white: Double,
    tick: Int,
  ): Unit = {
    val long  = s.kind.trail > 0.3
    val plain = s.kind === ShellKind.Peony || s.kind === ShellKind.Ring
    StarLayer.values.foreach { layer =>
      val color = if (layer === StarLayer.Core) s.coreColor else s.color
      val mine  = live.filter(_.star.layer === layer)
      (0 until count).foreach { j =>
        val k     = j / count.toDouble * 0.85 + 0.15
        val tint  =
          mix(mix(hex("#fff0cf"), color, white), if (plain) s.color else hex("#e2551c"), k * 0.75)
        val show  = if (s.kind === ShellKind.Ring) seg(d, 0.08, 0.24) else 1.0
        val a     = (if (long) 0.78 else 0.5) * (0.25 + 0.75 * fade) * math.exp(-k * 2.3) * show
        val wide  = u * 1.5 * (1.0 - k * 0.62)
        val lines = mine.filter { o =>
          val dim = o.life > 0.62 && hash(o.index * 13 + tick) < 0.4
          o.trail.length >= 2 * j + 4 && !(dim && j < 2)
        }
        // Near the middle the lines are over each other. They are thin paper there and not many lights, so they are paler.
        val all   = lines.length * wide / Tau
        val near  = lines.count(o => math.hypot(o.trail(2 * j + 2), o.trail(2 * j + 3)) * size < all) * wide / Tau
        lines.foreach { o =>
          val (px, py) = (o.trail(2 * j) * size, o.trail(2 * j + 1) * size)
          val (qx, qy) = (o.trail(2 * j + 2) * size, o.trail(2 * j + 3) * size)
          val (p, q)   = (math.hypot(px, py), math.hypot(qx, qy))
          def part(x0: Double, y0: Double, x1: Double, y1: Double, round: Boolean, a: Double): Unit =
            shapes.line(x + x0, y + y0, x + x1, y + y1, wide, round, tint, a)
          if (q >= near) part(px, py, qx, qy, round = true, a)
          else if (p <= near) part(px, py, qx, qy, round = false, a * (p + q) / 2.0 / near)
          else {
            val k        = (near - q) / (p - q)
            val (mx, my) = (lerp(qx, px, k), lerp(qy, py, k))
            part(px, py, mx, my, round = false, a)
            part(mx, my, qx, qy, round = false, a * (near + q) / 2.0 / near)
          }
        }
      }
    }
  }

  /** The stars: a white hot point in a colored glow. */
  private def heads(
    shapes: Shapes,
    s: Shell,
    d: Double,
    live: Vector[Burning],
    x: Double,
    y: Double,
    size: Double,
    u: Double,
    fade: Double,
    white: Double,
    tick: Int,
  ): Unit =
    StarLayer.values.foreach { layer =>
      val color           = if (layer === StarLayer.Core) s.coreColor else s.color
      val shining         = live.filter(_.star.layer === layer).flatMap { o =>
        val twinkle = if (o.life > 0.55) hash(o.index * 31 + tick) else 1.0
        Option.when(twinkle > 0.42)((o, twinkle > 0.8))
      }
      val (large, little) = shining.partition { case (_, big) => big }
      List((little, 1.8, 0.7), (large, 2.4, 1.0)).foreach {
        case (group, outer, inner) =>
          List((color, outer, 0.85), (mix(color, Color.White, 0.42), inner, 1.0)).foreach {
            case (tint, r, a) =>
              val color = mix(hex("#fff6e0"), tint, white)
              val z     = r * u * (0.6 + 0.4 * fade) * lerp(0.35, 1.0, seg(d, 0.0, 0.22))
              group.foreach {
                case (o, _) =>
                  shapes.disc(x + o.trail(0) * size, y + o.trail(1) * size, z, color, a * (0.2 + 0.8 * fade))
              }
          }
      }
    }

  private def embersOf(
    shapes: Shapes,
    s: Shell,
    d: Double,
    live: Vector[Burning],
    x: Double,
    y: Double,
    size: Double,
    u: Double,
    fade: Double,
    tick: Int,
  ): Unit = {
    val embers  = new Embers(hex("#ff6a1e"), hex("#ffdc9a"))
    val longest = if (s.kind === ShellKind.Willow) 1.5 else 0.95
    live.foreach { o =>
      (0 until s.kind.embers).foreach { m =>
        val h    = o.index * 41 + m * 7 + s.id * 523
        val born = (m + hash(h)) / s.kind.embers * s.kind.life * 0.8
        val age  = d - born
        val life = longest * (0.35 + 0.65 * hash(h + 3))
        if (age >= 0.0 && age <= life) {
          val (a, b) = Fireworks.flight(s.kind, o.star, born)
          val j      = 0.05 * (1.0 - math.exp(-3.0 * age))
          embers.add(
            shapes,
            x + (a + (hash(h + 1) - 0.5) * j * 2.0) * size,
            y + (b + (hash(h + 2) - 0.5) * j * 2.0 + 0.045 * age * age + 0.012 * age) * size,
            u * (0.5 + 0.55 * hash(h + 4)),
            math.pow(1.0 - age / life, 1.2) * (0.3 + 0.7 * hash(h + tick * 17)) * (0.35 + 0.65 * fade),
          )
        } else ()
      }
    }
  }

  /** A shell goes up with a thin tail of sparks. `d` goes from -1 to 0. */
  def climb(shapes: Shapes, s: Shell, d: Double, x: Double, y: Double, y0: Double, amb: Double, u: Double): Unit = {
    val embers                             = new Embers(hex("#ff7a2c"), hex("#fff2d2"))
    val tick                               = (amb * 26.0).toInt
    def place(q: Double): (Double, Double) = {
      val k = out(unit(1.0 + q))
      (
        x + math.sin(k * 9.0 + s.id) * 2.4 * u * (1.0 - k) + (1.0 - k) * (hash(s.id) - 0.5) * 40.0 * u,
        lerp(y0, y, k),
      )
    }
    (0 until 46).foreach { i =>
      val back = hash(i + s.id * 50) * 0.42
      val born = d - back
      if (born >= -1.0) {
        val (a, b) = place(born)
        embers.add(
          shapes,
          a + (hash(i * 3 + s.id) - 0.5) * back * 26.0 * u,
          b + back * back * 46.0 * u,
          u * (0.5 + 0.5 * hash(i * 5)),
          (1.0 - back / 0.42) * (0.35 + 0.65 * hash(i + tick * 11)) * (1.0 - seg(d, -0.16, 0.0) * 0.7),
        )
      } else ()
    }
    val (a, b)                             = place(d)
    shapes.soft(a, b, 9.0 * u, 9.0 * u, hex("#ffdf9c"), 0.7 * (1.0 - seg(d, -0.2, 0.0)), Fall)
  }

  /** The exhaust of the rocket on its way from `from` to `to`. */
  def plume(shapes: Shapes, t: Double, from: (Double, Double), to: (Double, Double), amb: Double, u: Double): Unit =
    if (t < CardTime.Lift || t > CardTime.Burst + 0.8) ()
    else {
      val (fx, fy) = from
      val (tx, ty) = to
      val embers   = new Embers(hex("#ff6a20"), hex("#fff4d6"))
      val time     = CardTime.Burst - CardTime.Lift
      val tick     = (amb * 26.0).toInt
      (0 until 1300).foreach { i =>
        val h    = i * 11
        val born = CardTime.Lift + (i + hash(h)) / 1300.0 * time
        val age  = t - born
        val life = 0.25 + 0.8 * math.pow(hash(h + 1), 2.0)
        if (age >= 0.0 && age <= life) {
          val e = math.pow((born - CardTime.Lift) / time, 1.5)
          val z = lerp(1.0, 0.42, e)
          val k = 1.0 - math.exp(-5.0 * age)
          val a = (hash(h + 2) - 0.5) * 1.1
          val y = lerp(fy, ty, e) + (13.0 + math.cos(a) * k * 26.0 + 30.0 * age * age) * u * z
          if (y <= fy + 17.0 * u)
            embers.add(
              shapes,
              lerp(fx, tx, e) + math.sin(a) * k * 24.0 * u * z,
              y,
              u * z * (0.24 + 0.4 * hash(h + 3)),
              math.pow(1.0 - age / life, 0.9) * (0.4 + 0.6 * hash(h + tick * 7)),
            )
          else ()
        } else ()
      }
      if (t < CardTime.Burst) {
        val e = math.pow(seg(t, CardTime.Lift, CardTime.Burst), 1.5)
        val z = lerp(1.0, 0.42, e)
        val x = lerp(fx, tx, e)
        val y = lerp(fy, ty, e)
        shapes.soft(x, y + 17.0 * u * z, 5.5 * u * z, 24.0 * u * z, hex("#fff0c4"), 1.0, 1.3)
        shapes.soft(x, y + 24.0 * u * z, 9.0 * u * z, 42.0 * u * z, hex("#ffa23c"), 0.75, 1.5)
        shapes.soft(x, y + 12.0 * u * z, 46.0 * u * z, 46.0 * u * z, hex("#ff9a3c"), 0.5, Fall)
      } else ()
    }

  /** A burning fuse, like a sparkler. */
  def fuse(shapes: Shapes, x: Double, y: Double, amb: Double, u: Double): Unit = {
    val tick = (amb * 24.0).toInt
    (0 until 26).foreach { i =>
      val a     = hash(i * 7 + tick * 13) * Tau
      val l     = u * (2.2 + 9.0 * math.pow(hash(i * 3 + tick * 29), 2.0))
      val g     = l * l * 0.035 / u
      val z     = l * 0.25
      val ex    = x + math.cos(a) * l
      val ey    = y + math.sin(a) * l + g
      val color = if (i % 3 === 0) hex("#fff3d0") else hex("#ffc25e")
      def ray(x0: Double, y0: Double, x1: Double, y1: Double): Unit =
        shapes.line(x0, y0, x1, y1, u * 0.2, round = false, color, 0.85)
      // A spark falls a little, so its way is a curve. 3 short lines look the same.
      def way(k: Double): (Double, Double)                          = {
        val (p, q, r) = ((1.0 - k) * (1.0 - k), 2.0 * k * (1.0 - k), k * k)
        (
          p * (x + math.cos(a) * z) + q * (x + math.cos(a) * l * 0.7) + r * ex,
          p * (y + math.sin(a) * z) + q * (y + math.sin(a) * l * 0.7) + r * ey,
        )
      }
      (0 until 3).foreach { j =>
        val ((x0, y0), (x1, y1)) = (way(j / 3.0), way((j + 1) / 3.0))
        ray(x0, y0, x1, y1)
      }
      if (hash(i + tick * 5) > 0.6)
        List(-0.9, 0.1, 1.0).foreach(o => ray(ex, ey, ex + math.cos(a + o) * u * 1.1, ey + math.sin(a + o) * u * 1.1))
      else ()
    }
    shapes.soft(x, y, 2.6 * u, 2.6 * u, Color.White, 1.0, 1.4)
    shapes.soft(x, y, 13.0 * u, 13.0 * u, hex("#ff9a3c"), 0.5, Fall)
  }

  /** The golden waterfall of sparks under the bridge. */
  def curtain(shapes: Shapes, x0: Double, x1: Double, y0: Double, y1: Double, amb: Double, k: Double, u: Double): Unit =
    if (k <= 0.0) ()
    else {
      val embers = new Embers(hex("#ff8a2c"), hex("#fff2cc"))
      val tick   = (amb * 26.0).toInt
      (0 until 620).foreach { i =>
        val p = (hash(i) + amb * (0.55 + 0.4 * hash(i + 900))) % 1.0
        val y = y0 + (y1 - y0) * 1.15 * p * p
        if (y <= y1)
          embers.add(
            shapes,
            lerp(x0, x1, hash(i + 2000)) + (hash(i + 3000) - 0.5) * p * 4.0 * u,
            y,
            u * (0.55 + 0.5 * hash(i + 50)),
            k * (1.0 - p * 0.75) * (0.35 + 0.65 * hash(i + tick * 3)),
          )
        else ()
      }
      shapes.line(x0, y0, x1, y0, 1.1 * u, round = false, hex("#ffe6ae"), 0.75 * k)
    }

  /** The light of the fireworks on the water below `yw`. */
  def shine(shapes: Shapes, amb: Double, yw: Double, height: Double, spots: Seq[WaterLight]): Unit =
    spots.filter(_.strength >= 0.03).foreach { spot =>
      (0 until 3).foreach { level =>
        val color = mix(spot.color, Color.White, level * 0.22)
        val show  = spot.strength * (if (level === 0) 0.2 else if (level === 1) 0.42 else 0.75)
        (level until 66 by 3).foreach { i =>
          val q       = hash(i * 7 + spot.x.toInt)
          val y       = yw + math.pow(q, 1.5) * (height - yw) * 0.96 + 2.0
          val twinkle = 0.5 + 0.5 * math.sin(amb * (3.0 + hash(i) * 4.0) + i * 2.4)
          if (twinkle >= level * 0.22) {
            val spread = spot.width * (0.16 + 0.5 * q)
            val a      = spot.x + (hash(i * 3) + hash(i * 5 + 1) - 1.0) * spread + math.sin(amb * 2.0 + y * 0.09) * 3.0
            val l      = spot.width * (0.03 + 0.11 * q) * (0.4 + 0.6 * twinkle)
            val h      = (0.7 + q * 1.7) * height / 720.0
            shapes.oval(a, y, l, h, color, show)
          } else ()
        }
      }
    }

  /** The sun. `low` is 1 at the horizon and 0 when the sun is high. */
  def sun(x: Double, y: Double, r: Double, low: Double): Unit = {
    import pen.{c, ink}
    val core = mix(hex("#fffdf2"), hex("#fff0bc"), low)
    val mid  = mix(hex("#fffae0"), hex("#ffdc8c"), low)
    val rim  = mix(hex("#fff4c8"), hex("#ffbe5e"), low)
    val w    = r * lerp(1.42, 1.09, low)
    pen.saved {
      c.translate(x, y)
      c.scale(1, 1.0 - 0.085 * low)
      val g = c.createRadialGradient(0, 0, 0, 0, 0, w)
      List(
        (0.0, core, 1.0),
        (lerp(0.2, 0.25, low), core, 1.0),
        (lerp(0.5, 0.68, low), mid, 1.0),
        (lerp(0.64, 0.88, low), rim, lerp(0.9, 1.0, low)),
        (lerp(0.78, 0.95, low), rim, 0.5),
        (lerp(0.89, 0.98, low), rim, 0.16),
        (1.0, rim, 0.0),
      ).foreach { case (at, color, a) => g.addColorStop(at, color.alpha(a)) }
      ink(g)
      c.beginPath()
      c.arc(0, 0, w, 0, Tau)
      c.fill()
    }
  }

  /** The path of the sun on the sea between `y0` and `y1`: many small flashes. `half` gives half of its width. */
  def path(
    shapes: Shapes,
    sx: Double,
    horizon: Double,
    y0: Double,
    y1: Double,
    height: Double,
    half: Double => Double,
    amb: Double,
    k: Double,
    color: Color,
    hot: Color,
    seed: Int,
  ): Unit =
    if (k <= 0.01) ()
    else {
      (0 until 74).foreach { i =>
        val h       = seed * 211 + i * 5
        val y       = lerp(y0, y1, hash(h))
        val depth   = (y - horizon) / (height - horizon)
        val e       = (hash(h + 1) + hash(h + 2) + hash(h + 3)) / 1.5 - 1.0
        val twinkle =
          math.pow(0.5 + 0.5 * math.sin(amb * (1.6 + 3.4 * hash(h + 4)) + hash(h + 1) * 40.0), 2.2)
        val a       = twinkle * (1.0 - math.abs(e) * 0.75)
        if (a >= 0.06) {
          val i = if (a > 0.55) 2 else if (a > 0.25) 1 else 0
          shapes.oval(
            sx + e * half(depth) + math.sin(amb * 0.9 + y * 0.05) * (1.0 + depth * 6.0),
            y,
            half(depth) * (0.05 + 0.13 * hash(h + 2)) * (0.5 + 0.5 * twinkle) + 1.5,
            (0.55 + depth * 2.5) * height / 720.0 * (0.6 + 0.6 * twinkle),
            mix(color, hot, i / 2.0),
            k * (if (i === 0) 0.34 else if (i === 1) 0.62 else 0.95),
          )
        } else ()
      }
    }
}
