package kevinlee.newyear.paint

import cats.syntax.all.*
import kevinlee.newyear.card.*
import kevinlee.newyear.card.Color.{hex, mix}
import kevinlee.newyear.card.Ease.*
import kevinlee.newyear.sheet.*

/** The place of the rocket on the picture, for the button on it. */
final case class RocketPlace(x: Double, y: Double, radius: Double)

/** Sydney: the rocket on a barge, the Opera House, the Harbour Bridge and the fireworks. */
final private[paint] class Sydney(pen: Pen, light: Light) {

  import pen.{light as _, *}

  private def sparkSize: Double = clamp(math.min(H, W * 1.35) / 640.0, 0.55, 1.7)

  private def shellAt(s: Shell, yw: Double): (Double, Double, Double) =
    (W * (0.5 + s.x * 0.45), yw * (1.0 - s.y * 0.94) + 6.0, math.min(W * 0.33, H * 0.325) * s.size)

  private def fireworks(t: Double, amb: Double, yw: Double): Unit = pen.light { shapes =>
    Fireworks.shells.foreach { s =>
      val d            = t - s.burst
      val (x, y, size) = shellAt(s, yw)
      if (d >= 0.0 && d <= s.kind.life) light.burst(shapes, s, d, x, y, size, amb, sparkSize)
      else if (s.id > 0 && d > -1.0 && d < 0.0) light.climb(shapes, s, d, x, y, yw, amb, sparkSize)
      else ()
    }
  }

  private def sail(x: Double, w: Double, h: Double, side: Double, g: SkyGlow): Unit = saved {
    c.translate(x, -4.4)
    c.scale(side, 1)
    ink(
      across(
        0,
        w,
        mix(hex("#fff6e6"), g.color, g.strength * 0.5),
        mix(hex("#e6d3d6"), g.color, g.strength * 0.4),
        mix(hex("#b79fc2"), g.color, g.strength * 0.3),
      )
    )
    c.fill(
      path(
        s"M0 0C${w * 0.03} ${-h * 0.62} ${w * 0.4} ${-h * 0.96} $w ${-h}C${w * 0.87} ${-h * 0.72} ${w * 0.82} ${-h * 0.36} ${w * 0.88} 0Z"
      )
    )
    fill(
      s"M$w ${-h}C${w * 0.87} ${-h * 0.72} ${w * 0.82} ${-h * 0.36} ${w * 0.88} 0L${w * 0.7} 0C${w * 0.66} ${-h * 0.4} ${w * 0.76} ${-h * 0.76} $w ${-h}Z",
      hex("#5b4170"),
    )
    fill(
      s"M${w * 0.95} ${-h * 0.86}C${w * 0.85} ${-h * 0.62} ${w * 0.81} ${-h * 0.32} ${w * 0.86} 0L${w * 0.735} 0C${w * 0.7} ${-h * 0.36} ${w * 0.78} ${-h * 0.66} ${w * 0.95} ${-h * 0.86}Z",
      hex("#ffb45e"),
    )
    List(0.14, 0.28, 0.42).foreach { q =>
      line(
        s"M${w * q} 0C${w * (q + 0.04)} ${-h * 0.52} ${w * (0.46 + q * 0.2)} ${-h * 0.88} $w ${-h}",
        "#9c86ae88",
        0.2,
      )
    }
  }

  private def leaves(x: Double, y: Double, size: Double, count: Int, seed: Int, color: Color, amb: Double): Unit = {
    val r = Dice(seed)
    (0 until count).foreach { i =>
      val a     = r.roll() * Tau
      val e     = math.sqrt(r.roll()) * size
      val q     = size * (0.1 + r.roll() * 0.13)
      val sway  = math.sin(amb * 0.9 + i) * size * 0.012
      val angle = r.roll() * 3.0
      oval(x + math.cos(a) * e * 1.35 + sway, y + math.sin(a) * e * 0.8, q * 1.5, q * 0.8, color, angle)
    }
  }

  private def farShore(): Unit = {
    fill("M-160 2V-7Q-120 -13 -90 -9T-34 -10T26 -8T84 -12T170 -8V2Z", hex("#33255f"))
    (0 until 40).foreach { i =>
      if (i * 37 % 5 < 3) box(-150.0 + i * 7.7, -3.5 - (i * 13 % 4), 0.7, 0.7, hex("#ffce8a")) else ()
    }
  }

  private def houses(): Unit = {
    city(-124, -74, 7, 27, hex("#241b52"), hex("#ffcf86"), 5, 0.42)
    saved {
      c.translate(if (tall) 14 else 9, 0)
      box(-90.4, -42, 1.2, 40, hex("#5a4a92"))
      fill("M-93.4 -40.5H-86.2L-87.6 -45.6H-92Z", hex("#e8b45a"))
      box(-92.8, -42.8, 6, 0.9, hex("#fff0c4"))
      box(-90.1, -53, 0.6, 8, hex("#e8b45a"))
    }
    city(82, 160, 5, 22, hex("#241b52"), hex("#ffcf86"), 9, 0.4)
  }

  /** The upper side of the arch of the bridge, from -1 to 1. */
  private def upper(u: Double): Double = -11.0 - 30.0 * (1.0 - u * u)
  private def x0(u: Double): Double    = 26.0 + 41.0 * u

  /** The lamps and the flag on the bridge. They move all the time. */
  private def onBridge(v: View, dx: Double, amb: Double): Unit = {
    val place = v.place(dx)
    shapes { shapes =>
      // The pylons hide the first and the last lamp.
      (1 to 25).foreach { i =>
        val u = i / 13.0 - 1.0
        shapes.disc(
          place.x(x0(u), 0),
          place.y(0, upper(u) - 1.25),
          0.46 * v.scale,
          hex("#ffd48a"),
          0.65 + 0.35 * math.sin(amb * 3.0 + i),
        )
      }
    }
    sheet(Lay.in(v, dx, "bridgeFlag", 0, Refresh.Every(1.0 / 30.0)).within(25, -49, 32, -42)) {
      val wave = math.sin(amb * 4.0) * 0.7
      fillNow(s"M26.1 -46.4q2.6 $wave 5 0v2.8q-2.4 ${-wave} -5 0z", hex("#4f66b8"))
    }
  }

  private def bridge(g: SkyGlow): Unit = {
    val rim              = mix(hex("#8a7cc6"), g.color, g.strength * 0.7)
    val dark             = hex("#352c72")
    def lower(u: Double) = -9.0 - 24.5 * (1.0 - u * u)
    val parts            = 24
    c.lineCap = "round"
    c.strokeStyle = dark.css
    (0 to parts).foreach { i =>
      val u = i / parts.toDouble * 2.0 - 1.0
      val n = (i + 1) / parts.toDouble * 2.0 - 1.0
      c.lineWidth = 0.62
      c.beginPath()
      c.moveTo(x0(u), upper(u))
      c.lineTo(x0(u), lower(u))
      if (i < parts) c.lineTo(x0(n), upper(n)) else ()
      c.stroke()
      c.lineWidth = 0.34
      c.beginPath()
      c.moveTo(x0(u), lower(u))
      c.lineTo(x0(u), -9)
      c.stroke()
    }
    List[(Double => Double, Double, Color, Double)](
      (upper, 1.9, dark, 0.0),
      (lower, 1.7, dark, 0.0),
      (upper, 0.5, rim, 0.62),
      (lower, 0.36, rim, 0.55),
    ).foreach {
      case (curve, w, color, above) =>
        c.strokeStyle = color.css
        c.lineWidth = w
        c.beginPath()
        (0 to 48).foreach { i =>
          val u = i / 24.0 - 1.0
          if (i === 0) c.moveTo(x0(u), curve(u) - above) else c.lineTo(x0(u), curve(u) - above)
        }
        c.stroke()
    }
    box(-36, -9.6, 210, 2.3, dark)
    box(-36, -9.9, 210, 0.45, rim)
    steps(-34, 170, 3.4)(x => disc(x, -10.7, 0.42, hex("#ffe2a8")))
    box(25.8, -46.4, 0.35, 5, dark)
    List(-20.4, -14.4, 67.2, 73.2).foreach { x =>
      box(x, -22, 4.4, 24, down(-22, 0, hex("#745a80"), hex("#b07c7c"), hex("#e8ab80")))
      box(x + 3.2, -22, 1.2, 24, hex("#5e4668"))
      box(x - 0.4, -23, 5.2, 1.4, hex("#a07f92"))
      box(x + 0.5, -24.4, 3.4, 1.6, hex("#8a6d88"))
      List(-18.0, -13.0).foreach(y => box(x + 1.1, y, 1.3, 2.6, hex("#54406a")))
    }
  }

  /** The Opera House, under 1/3 of the width of the picture. */
  private def operaHouse(g: SkyGlow): Unit = {
    sail(-67, 8, 9, -1, g)
    sail(-53, 13, 16, -1, g)
    sail(-61, 22, 30, 1, g)
    sail(-47, 17, 22, 1, g)
    sail(-36.5, 12, 14.5, 1, g)
    sail(-74, 7, 8, 1, g)
    box(-80, -4.6, 57, 6.6, down(-5, 1, hex("#a86a66"), hex("#5c3a52")))
    box(-80, -4.8, 57, 0.7, hex("#ffcc98"))
    steps(-78, -24, 1.9)(x => box(x, -2.9, 1.05, 1, hex("#ffd48a")))
    (0 until 9).foreach { i =>
      People.body(pen, -76.0 + i * 6.1, -4.7, 2.3, Clothes.dark(hex("#3a2348"), 0))
    }
  }

  private def boats(v: View, amb: Double): Unit = {
    val x                      = -40.0 + (amb * 0.8 + 6.0) % 70.0
    def boat(key: String): Lay = Lay.in(v, 0, key, 0.8, Refresh.Still)
    sheet(boat("ferry").placed(_.move(x, 5)).within(-1, -7, 17, 4)) {
      fill("M0 0h16l-2 2.8h-12z", hex("#0e5a48"))
      round(2, -2.4, 11.4, 2.6, 0.5, hex("#f8eac0"))
      round(5, -4, 5, 1.8, 0.4, hex("#f8eac0"))
      (0 until 6).foreach(i => box(2.9 + i * 1.7, -1.8, 1, 1, hex("#ffb347")))
      box(7.2, -6, 0.3, 2.2, hex("#f8eac0"))
    }
    List((52.0, 3.0, 1.0), (70.0, 7.5, 1.35), (-66.0, 9.0, 1.4)).foreach {
      case (q, z, k) =>
        sheet(
          boat(s"boat$q")
            .placed(_.move(q + math.sin(amb * 0.3 + q) * 1.5, z + math.sin(amb + q) * 0.15).scale(k, k))
            .within(-4, -8, 4, 2)
        ) {
          fill("M-3 0H3L2 1.3H-2.2Z", hex("#efe3ea"))
          fill("M-.1 -.4V-7L3 -.4Z", hex("#fff4e2"))
          fill("M-.5 -.4V-5.6L-2.6 -.4Z", hex("#d9c6d8"))
          disc(0, -7.2, 0.3, hex("#ff8a5a"))
        }
    }
  }

  /** The smoke of the start. */
  private def startSmoke(t: Double, bx: Double, by: Double, u: Double): Unit = {
    val k = seg(t, CardTime.Lift, CardTime.Lift + 3.4)
    val r = Dice(12)
    sheet(
      Lay
        .flat("smoke", 0.5, Refresh.Every(1.0 / 40.0))
        .fade(0.6 * (1.0 - seg(t, CardTime.Lift + 1.8, CardTime.Lift + 8.4)))
        .within(bx - 36.0 * u, by - 28.0 * u, bx + 36.0 * u, by + 8.0 * u)
    ) {
      val puffs = (0 until 19).toList.map { i =>
        (
          bx + math.sin(i * 2.4) * (4.0 + i * 1.15) * u * k,
          by - 3.0 * u - (i * 7 % 19) * 0.8 * u * k,
          (3.0 + r.roll() * 3.0) * u * (0.5 + k * 0.8),
        )
      }
      List((hex("#8d80bd"), 1.0, 0.0), (hex("#b3a7d8"), 0.8, 0.22)).foreach {
        case (color, s, m) =>
          ink(color)
          c.beginPath()
          puffs.foreach {
            case (x, y, q) =>
              c.moveTo(x + q * s, y - q * m)
              c.arc(x - q * m * 0.5, y - q * m, q * s, 0, Tau)
          }
          c.fill()
      }
    }
  }

  private def rocket(): Unit = {
    fill("M-5 -10.5L-9.6 -3.2H-5ZM5 -10.5L9.6 -3.2H5Z", hex("#a8321a"))
    ink(across(-5, 5, hex("#fffaf0"), hex("#fff0d6"), hex("#dcc0a8")))
    c.fill(path("M0 -32C5.4 -26.6 5.6 -21 5 -16H-5C-5.6 -21 -5.4 -26.6 0 -32Z"))
    box(-5, -16.4, 10, 11.6, across(-5, 5, hex("#f4754a"), hex("#e4572e"), hex("#b63a1e")))
    box(-5, -14, 10, 1.8, hex("#ffd166"))
    box(-5, -8.6, 10, 1.8, hex("#ffd166"))
    disc(0, -20.4, 2, hex("#3a4fa0"))
    disc(0, -20.4, 1.35, hex("#9fd0ff"))
  }

  /** The end of the fuse. The spark goes there from the end of the cord to the rocket. */
  private def fuseEnd(f: Double): (Double, Double) =
    (lerp(8.0, 2.4, f), -0.6 - f * 3.6 - math.sin(f * 3.0) * 1.6)

  private def people(t: Double, amb: Double): Unit = {
    val dark                  = hex("#0a0922")
    val height                = H * (if (tall) 0.085 else 0.17)
    def cheer(i: Int): Double =
      if (t > CardTime.Burst) unit(0.35 + 0.75 * math.sin(amb * 2.2 + i * 1.9))
      else if (t > CardTime.Lift) 0.1
      else 0.0
    val places                =
      if (tall)
        List((0.07, 0.955), (0.17, 0.95), (0.29, 0.945), (0.62, 0.955), (0.74, 0.955), (0.86, 0.95), (0.95, 0.95))
      else
        List(
          (0.035, 0.935),
          (0.085, 0.935),
          (0.13, 0.95),
          (0.185, 0.975),
          (0.8, 0.975),
          (0.855, 0.945),
          (0.905, 0.925),
          (0.965, 0.92),
        )
    val group                 = places.zip(List(1.0, 0.92, 0.62, 1.02, 0.95, 1.03, 0.6, 1.0)).zipWithIndex.map {
      case (((x, y), size), i) => (x * W, y * H, height * size, if (i % 2 === 0) -1.0 else 1.0, cheer(i))
    }
    sheet(Lay.flat("people", 1.6, Refresh.Still).within(-20, H * 0.7, W + 20.0, H + 20.0)) {
      if (tall)
        fillNow(
          s"M-20 ${H + 20.0}V${H * 0.945}Q${W * 0.3} ${H * 0.92} ${W * 0.5} ${H * 0.945}T${W + 20.0} ${H * 0.935}V${H + 20.0}Z",
          dark,
        )
      else
        fillNow(
          s"M-20 ${H + 20.0}V${H * 0.9}Q${W * 0.12} ${H * 0.9} ${W * 0.2} ${H * 0.955}T${W * 0.36} ${H + 20.0}ZM${W + 20.0} ${H + 20.0}V${H * 0.88}Q${W * 0.86} ${H * 0.9} ${W * 0.78} ${H * 0.96}T${W * 0.64} ${H + 20.0}Z",
          dark,
        )
      group.foreach {
        case (x, y, h, side, _) => People.body(pen, x, y, h, Clothes.dark(dark, 0).copy(side = side))
      }
    }
    solid(shapes =>
      group.foreach { case (x, y, h, side, up) => People.arms(shapes, Affine.Identity, x, y, h, dark, up, side) }
    )
  }

  private def figTree(amb: Double): Unit = sheet(
    Lay
      .flat("figTree", 1.6, Refresh.Every(1.0 / 10.0))
      .within(W - 350.0 * H / 720.0, -100.0 * H / 720.0, W + 20.0, 190.0 * H / 720.0)
  ) {
    val dark = hex("#0a0922")
    val k    = H / 720.0
    lineNow(
      s"M${W + 20.0} ${40.0 * k}Q${W - 90.0 * k} ${64.0 * k} ${W - 210.0 * k} ${36.0 * k}M${W - 70.0 * k} ${54.0 * k}Q${W - 120.0 * k} ${100.0 * k} ${W - 170.0 * k} ${112.0 * k}",
      dark,
      9.0 * k,
    )
    List(
      (60, 20, 90, 60, 1),
      (150, 30, 62, 46, 2),
      (215, 36, 40, 34, 3),
      (160, 108, 42, 34, 4),
      (50, 96, 60, 44, 5),
    ).foreach { case (x, y, size, n, i) => leaves(W - x * k, y * k, size * k, n, i, dark, amb) }
  }

  /** Draws the scene, and gives the place of the rocket. */
  def draw(t: Double, amb: Double): RocketPlace = {
    import CardTime.{Burst, Lift}

    val v     = view(Shot(158, 104, if (tall) 0.66 else 0.73, 0, 0, 0, _ => 1.0))
    val yw    = v.y(0)
    val g     = Fireworks.glowAt(t)
    val drift = (t + amb * 0.1) * 0.1
    val falls = Fireworks.waterfall(t)

    sky(yw, hex("#080b28"), hex("#161b52"), hex("#3d2f70"), hex("#7f427a"), hex("#d9707a"))
    stars(150, 3, amb, yw * 0.74, 1.0 - g.strength * 0.5)
    fireworks(t, amb, yw)
    sheet(Lay.in(v, drift * 0.3, "farShore", 0.5, Refresh.Still).within(-161, -15, 171, 3))(farShore())
    sheet(Lay.in(v, drift * 0.55, "houses", 0.6, Refresh.Still).within(-126, -54, 172, 2))(houses())
    // The color of the fireworks on the buildings can be some frames late.
    val (red, green, blue) = g.color.channels
    val shine              = Refresh.Near(
      if (g.strength < 0.02) 0.0 else math.rint(g.strength * 14.0) + (red * 3 + green * 5 + blue * 7) / 10000.0,
      100.0,
    )
    sheet(Lay.in(v, drift, "bridge", 0.9, shine).within(-37, -47, 175, 3))(bridge(g))
    onBridge(v, drift, amb)
    if (falls > 0.0)
      pen.light(v.place(drift)) { shapes =>
        light.curtain(shapes, -13, 65, -7.4, 0.4, amb, falls, math.max(0.2, 1.15 * sparkSize / v.scale))
        shapes.soft(26, -3, 46, 11, hex("#ffab4a"), 0.3 * falls, 2.4)
      }
    else ()
    val opera = Lay.in(v, drift * 1.25, "opera", 1, shine).placed(_.move(-72, 0).scale(0.84, 0.84).move(74, 0))
    sheet(opera.within(-83, -35, -22, 3))(operaHouse(g))
    solid { shapes =>
      (0 until 9).foreach { i =>
        val up = if (t > Burst) 0.5 + 0.5 * math.sin(amb * 3.0 + i * 2.0) else 0.0
        People.arms(shapes, opera.place, -76.0 + i * 6.1, -4.7, 2.3, hex("#3a2348"), up, 1)
      }
    }
    bands(
      yw,
      amb,
      Vector(hex("#4a3a7c"), hex("#1b2160"), hex("#0a0e30")),
      List(
        WaterLight(v.x(-48), v.scale * 30.0, hex("#f0dcd2"), 0.75),
        WaterLight(v.x(-16), v.scale * 9.0, hex("#d9a184"), 0.6),
        WaterLight(v.x(72), v.scale * 9.0, hex("#d9a184"), 0.6),
      ),
    )
    pen.light { shapes =>
      val spots = Fireworks.shells.map { s =>
        val (x, _, size) = shellAt(s, yw)
        WaterLight(x, size * 1.5, s.color, 0.8 * Fireworks.glowOf(s, t))
      }
      light.shine(shapes, amb, yw, H, WaterLight(v.x(26), v.scale * 78.0, hex("#ffb04a"), 0.75 * falls) +: spots)
    }
    boats(v, amb)

    val rocketHeight = clamp(H * 0.155, 62, 128)
    val u            = rocketHeight / 30.0
    val bx           = W * 0.5 + v.scale * 3.0
    val by = math.min(H - rocketHeight * 0.42, yw + (H - yw) * (if (tall) 0.42 else 0.64)) + math.sin(amb * 1.3) * 2.0
    val e  = math.pow(seg(t, Lift, Burst), 1.5)
    val (ax, ay) = Fireworks.shells.headOption.fold((bx, by)) { s =>
      val (x, y, _) = shellAt(s, yw)
      (x, y)
    }
    val burnt    = seg(t, 0, Lift)
    val (fx, fy) = fuseEnd(burnt)

    if (t >= Lift && t < Lift + 8.4) startSmoke(t, bx, by, u) else ()
    val onBarge = Affine.moved(bx, by).scale(u, u)
    sheet(
      Lay
        .flat("barge", 1, Refresh.When(if (t < Lift) 1.0 + math.rint(burnt * 40.0) else 0.0))
        .placed(_ => onBarge)
        .within(-21, -33, 21, 8)
    ) {
      fill("M-20 0H20L15.5 7H-15.5Z", hex("#1a1746"))
      box(-20, -0.9, 40, 1.4, hex("#8a78b8"))
      (-3 until 4).foreach(i => disc(i * 5.0, 3.2, 0.8, hex("#ffcf86")))
      fill("M-3 -.6L-1.2 -7H1.2L3 -.6Z", hex("#453a7c"))
      if (t < Lift) {
        rocket()
        lineNow(s"M2.4 -4.2Q${(fx + 2.4) / 2.0} ${-4.6 + burnt * 0.2} $fx $fy", hex("#e9d9b8"), 0.55)
      } else ()
    }
    if (t > 0.0 && t < Lift) pen.light(light.fuse(_, bx + fx * u, by + fy * u, amb, u)) else ()
    pen.light(light.plume(_, t, (bx, by - 18.0 * u), (ax, ay), amb, u))
    if (t >= Lift && t < Burst) {
      val size   = u * lerp(1.0, 0.42, e)
      val flying = Affine.moved(lerp(bx, ax, e), lerp(by - 18.0 * u, ay, e)).scale(size, size).move(0, 17)
      // The flame is longer and shorter all the time. It has 5 pictures.
      val flame  = math.rint(math.sin(amb * 50.0) * 2.0)
      sheet(Lay.flat(s"rocket$flame", 1, Refresh.Still).placed(_ => flying).within(-10, -33, 10, 6)) {
        fillNow(s"M-3.6 -5Q0 ${13.0 + flame * 1.5} 3.6 -5Z", hex("#ffcf6b"))
        rocket()
      }
    } else ()
    people(t, amb)
    if (tall) () else figTree(amb)
    RocketPlace(bx, by - 17.0 * u, 19.0 * u)
  }
}
