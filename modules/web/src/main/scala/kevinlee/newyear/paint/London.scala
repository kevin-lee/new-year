package kevinlee.newyear.paint

import cats.syntax.all.*
import kevinlee.newyear.card.Color.hex
import kevinlee.newyear.card.Ease.*
import kevinlee.newyear.card.{CardTime, Color}
import kevinlee.newyear.sheet.*

/** London: Big Ben at midnight, the Palace of Westminster, and the red bus on Westminster Bridge beside the tower. */
final private[paint] class London(pen: Pen) {

  import pen.*

  private val Numerals: List[String] = List("XII", "I", "II", "III", "IIII", "V", "VI", "VII", "VIII", "IX", "X", "XI")

  private val gold: Color   = hex("#f0c060")
  private val window: Color = hex("#ffdf94")

  /** The camera of this scene. The circle that opens the scene needs it too. */
  def camera(k: Double): View = view(
    Shot(128, 118, if (tall) 0.74 else 0.87, k, 14, -57, s => math.min(W, H) * 2.6 / 5.7 / s)
  )

  private def stone(y0: Double, y1: Double): Gradient = down(y0, y1, hex("#7a6648"), hex("#b48e54"), hex("#ecbc6e"))

  private def pinnacle(x: Double, y: Double, h: Double, w: Double): Unit =
    fill(s"M${x - w / 2.0} ${y}L$x ${y - h}L${x + w / 2.0} ${y}Z", hex("#8a7148"))

  // --- the clock -------------------------------------------------------------------------------------------

  private def frameOfDial(): Unit = {
    box(-119, -119, 238, 238, hex("#4c3a22"))
    c.strokeStyle = gold.css
    c.lineWidth = 5
    c.strokeRect(-114, -114, 228, 228)
    c.lineWidth = 1.4
    c.strokeRect(-107, -107, 214, 214)
    bothSides { p =>
      bothSides { q =>
        saved {
          c.scale(p, q)
          line("M104 60Q100 84 84 92Q100 88 104 104Q88 100 92 84Q84 100 60 104", hex("#d8a84c"), 2.2)
          disc(95, 95, 5.4, hex("#2c5a7a"))
          disc(95, 95, 2.6, gold)
        }
      }
    }
  }

  private def face(): Unit = {
    val blue = hex("#1d3f63")
    disc(0, 0, 108, hex("#d8a24a"))
    disc(0, 0, 103.5, blue)
    val g    = c.createRadialGradient(-20, -26, 8, 0, 0, 100)
    g.addColorStop(0, "#fffdf4")
    g.addColorStop(0.6, "#fff0c8")
    g.addColorStop(1, "#ffdc98")
    disc(0, 0, 99, g)
    c.strokeStyle = blue.css
    (0 until 60).foreach { i =>
      val q = i / 60.0 * Tau
      c.lineWidth = if (i % 5 === 0) 2.6 else 0.9
      c.beginPath()
      c.moveTo(math.sin(q) * 88.0, -math.cos(q) * 88.0)
      c.lineTo(math.sin(q) * 97.0, -math.cos(q) * 97.0)
      c.stroke()
    }
    ring(0, 0, 87, blue, 1.3)
    ring(0, 0, 60, blue, 1.4)
    ring(0, 0, 56.6, hex("#c8963c"), 1.4)
    c.globalAlpha = 0.34
    (0 until 24).foreach { i =>
      val q = i / 24.0 * Tau
      c.lineWidth = 0.8
      bothSides { m =>
        c.beginPath()
        c.moveTo(math.sin(q) * 14.0, -math.cos(q) * 14.0)
        c.quadraticCurveTo(
          math.sin(q - m * 0.2) * 36.0,
          -math.cos(q - m * 0.2) * 36.0,
          math.sin(q) * 56.0,
          -math.cos(q) * 56.0,
        )
        c.stroke()
      }
    }
    ring(0, 0, 34, blue, 0.8)
    c.globalAlpha = 1.0
    Numerals.zipWithIndex.foreach {
      case (numeral, i) =>
        saved {
          c.rotate(i / 12.0 * Tau)
          text(numeral, 0, -65.5, 19, hex("#16324f"), CardFonts.Serif, 700)
        }
    }
  }

  private def hand(d: String): Unit = {
    c.translate(1.6, 1.6)
    fill(d, "#6b4a2244")
    c.translate(-1.6, -1.6)
    fill(d, hex("#12385f"))
    line(d, gold, 0.9)
  }

  private def onDial(place: Affine): Affine = place.move(14, -57).scale(5.7 / 100.0, 5.7 / 100.0)

  private def dial(): Unit = saved {
    c.translate(14, -57)
    c.scale(5.7 / 100.0, 5.7 / 100.0)
    frameOfDial()
    face()
  }

  /** The hands of the clock. The graphics chip turns them. */
  private def hands(v: View, t: Double): Unit = {
    def on(key: String): Lay = Lay.in(v, 0, key, 0, Refresh.Still).placed(onDial)
    sheet(on("hourHand").placed(_.turn(CardTime.hourAngle(t))).within(-9, -60, 9, 18))(
      hand("M-4.8 14L-3.4 4L-6 -30L0 -57L6 -30L3.4 4L4.8 14Z")
    )
    sheet(on("minuteHand").placed(_.turn(CardTime.minuteAngle(t))).within(-7, -94, 7, 28))(
      hand("M-3.2 24L-2.4 6L-3.6 -60L0 -91L3.6 -60L2.4 6L3.2 24Z")
    )
    sheet(on("middle").within(-8, -8, 8, 8)) {
      disc(0, 0, 6.8, gold)
      disc(0, 0, 3.2, hex("#12385f"))
    }
  }

  // --- the buildings ----------------------------------------------------------------------------------------

  private def tower(): Unit = {
    box(8, -50, 12, 51, stone(-66, 0))
    box(17.6, -50, 2.4, 51, "#6b553599")
    (0 until 6).foreach(i => box(8.55 + i * 2.0, -49, 0.5, 49, hex("#7d6238")))
    steps(-46.4, -3, 6.4) { y =>
      box(8, y - 1.3, 12, 0.5, hex("#d8a860"))
      (0 until 5).foreach(i =>
        round(9.3 + i * 2.0, y, 1, 3.9, 0.5, if ((i + y.toInt) % 3 === 0) window else hex("#5a462c"))
      )
    }
    List(7.5, 19.0).foreach(x => box(x, -65.4, 1.5, 66, hex("#d0a05a")))
    box(6.8, -51, 14.4, 1.3, gold)
    box(7, -65, 14, 15, stone(-66, -48))
    dial()
    box(6.4, -65.8, 15.2, 1.5, gold)
    box(7.7, -71.4, 12.6, 6, hex("#3c3020"))
    glow(14, -68, 11, hex("#a8e890"), 0.5)
    (0 until 6).foreach(i => round(8.2 + i * 2.06, -71, 1.3, 5.4, 0.65, hex("#dff4b0")))
    box(7, -72.6, 14, 1.5, gold)
    List(7.5, 20.5).foreach { x =>
      pinnacle(x, -72.2, 6, 1.3)
      disc(x, -78.2, 0.4, gold)
    }
    fill("M7.8 -72.6L11 -81.4H17L20.2 -72.6Z", hex("#3b5c68"))
    fill("M14 -72.6V-81.4H17L20.2 -72.6Z", hex("#294450"))
    (0 until 3).foreach(i => bothSides(m => disc(14.0 + m * (1.6 + i * 1.2), -74.4 - i * 0.1, 0.42, gold)))
    box(10.4, -84.6, 7.2, 3.6, gold)
    (0 until 4).foreach(i => round(11.0 + i * 1.6, -84.1, 0.95, 2.8, 0.45, hex("#5a3f20")))
    fill("M10.4 -84.6L14 -98L17.6 -84.6Z", hex("#3b5c68"))
    fill("M14 -98L17.6 -84.6H14Z", hex("#294450"))
    box(13.75, -103, 0.5, 6, gold)
    disc(14, -99.6, 0.85, gold)
  }

  private def palace(): Unit = {
    box(-114, -18, 123, 20, stone(-20, 0))
    steps(-112, 7, 3.4) { x =>
      List(-15.6, -10.8, -6.0).foreach { y =>
        round(x, y, 1.8, 3.3, 0.5, window)
        box(x + 0.8, y, 0.22, 3.3, hex("#7d6238"))
        box(x, y + 1.4, 1.8, 0.2, hex("#7d6238"))
      }
      box(x + 2.4, -19.8, 0.75, 20, hex("#d8a860"))
      pinnacle(x + 2.78, -19.6, 3.6, 1.1)
    }
    box(-114, -18.8, 123, 0.9, hex("#f0c880"))
    box(-114, -0.9, 123, 1.6, hex("#6b5535"))
  }

  private def unionFlag(w: Double): Unit = {
    val h                                              = w / 2.0
    val white                                          = Color.White
    val red                                            = hex("#cf2b36")
    def band(d: String, color: Color, q: Double): Unit = line(d, color, h * q)
    c.beginPath()
    c.rect(0, 0, w, h)
    c.clip()
    box(0, 0, w, h, hex("#1f3f86"))
    val diagonal                                       = s"M0 0L$w ${h}M$w 0L0 $h"
    val cross                                          = s"M${w / 2.0} 0V${h}M0 ${h / 2.0}H$w"
    band(diagonal, white, 0.2)
    band(diagonal, red, 0.075)
    band(cross, white, 0.34)
    band(cross, red, 0.2)
  }

  private def otherTowers(): Unit = {
    box(-104, -46, 15, 47, stone(-46, 0))
    List(-104.0, -89.0).foreach { x =>
      box(x - 1.0, -49.4, 2, 50, hex("#9c8050"))
      pinnacle(x, -49, 6.4, 2.2)
    }
    for {
      y <- List(-42.0, -34.0, -26.0)
      x <- List(-101.2, -97.5, -93.8)
    } round(x, y, 2.1, 5.6, 0.9, window)
    box(-104, -46.8, 15, 1, hex("#f0c880"))
    box(-96.7, -63, 0.45, 17, hex("#dfe6e6"))
    fill("M-49.4 -18V-28L-46.8 -31L-44 -51L-41.2 -31L-38.6 -28V-18Z", hex("#94794e"))
    fill("M-44 -51L-41.2 -31L-38.6 -28V-18H-44Z", hex("#6e5838"))
    for {
      y <- List(-27.0, -22.6)
      x <- List(-47.6, -44.7, -41.8)
    } round(x, y, 1.4, 3.1, 0.6, window)
  }

  private def bridge(): Unit = {
    val light = hex("#8fd0a8")
    box(20, -8, 170, 10, hex("#0c2733"))
    box(20, -8.8, 170, 1.7, hex("#3f7a5c"))
    box(20, -10, 170, 0.6, light)
    steps(21, 190, 1.3)(x => box(x, -9.8, 0.25, 1.3, hex("#5da07c")))
    steps(24, 190, 22) { x =>
      ink(hex("#2f6350"))
      c.beginPath()
      c.moveTo(x - 4.0, -7.4)
      c.lineTo(x + 22.0, -7.4)
      c.lineTo(x + 22.0, 1)
      c.lineTo(x + 19.5, 1)
      c.lineTo(x + 19.5, 0)
      c.ellipse(x + 9.0, 0, 10.5, 6, 0, 0, math.Pi, true)
      c.lineTo(x - 1.5, 1)
      c.lineTo(x - 4.0, 1)
      c.fill()
      c.strokeStyle = light.css
      c.lineWidth = 0.4
      c.beginPath()
      c.ellipse(x + 9.0, 0, 10.5, 6, 0, 0, math.Pi, true)
      c.stroke()
      List(2.0, 13.0).foreach { q =>
        box(x + q, -14, 0.4, 4.6, light)
        disc(x + q - 0.8, -14.3, 0.55, hex("#fff0c0"))
        disc(x + q + 0.2, -15, 0.55, hex("#fff0c0"))
        disc(x + q + 1.2, -14.3, 0.55, hex("#fff0c0"))
        glow(x + q + 0.2, -14.4, 6, hex("#ffd98a"), 0.6)
      }
    }
  }

  private def bus(): Unit = {
    val x     = 0.0
    val glass = hex("#ffeebc")
    round(x, -17.4, 12.6, 7.6, 0.7, hex("#d3202e"))
    box(x, -13.9, 12.6, 0.6, hex("#8c1019"))
    (0 until 6).foreach { i =>
      round(x + 0.8 + i * 1.92, -16.5, 1.5, 1.9, 0.2, glass)
      if (i < 5) round(x + 0.8 + i * 1.92, -12.8, 1.5, 1.8, 0.2, glass) else ()
    }
    box(x + 10.6, -13, 1.5, 2.9, hex("#5c0a12"))
    List(2.7, 9.6).foreach { q =>
      disc(x + q, -9.8, 1.1, hex("#141414"))
      disc(x + q, -9.8, 0.45, hex("#8a8f96"))
    }
    glow(x, -10.8, 7, hex("#fff0c0"), 0.4)
  }

  // --- near the camera ---------------------------------------------------------------------------------------

  /** The branches of the tree without leaves, by thickness. */
  private lazy val branches: Vector[Path] = {
    val levels                                                                  = Vector.fill(8)(new Path())
    val r                                                                       = Dice(5)
    def grow(x: Double, y: Double, a: Double, length: Double, depth: Int): Unit =
      levels.lift(depth).foreach { level =>
        val x1    = x + math.cos(a) * length
        val y1    = y + math.sin(a) * length
        level.moveTo(x, y)
        level.quadraticCurveTo(
          x + math.cos(a + 0.2) * length * 0.5,
          y + math.sin(a + 0.2) * length * 0.5,
          x1,
          y1,
        )
        val count = if (depth < 2) 3 else 2
        (0 until count).foreach { i =>
          val turn = a + (i - (count - 1) / 2.0) * (0.55 + r.roll() * 0.3) + (r.roll() - 0.5) * 0.35
          grow(x1, y1, turn, length * (0.68 + r.roll() * 0.16), depth + 1)
        }
      }
    grow(0, 0, -math.Pi / 2.0 + 0.1, 100, 0)
    levels
  }

  private def streetLamp(x: Double, k: Double): Unit = saved {
    val dark = hex("#04121a")
    c.translate(x, H * 0.95)
    c.scale(k, k)
    fill("M-13 4L-9 -16H9L13 4ZM-4 -14L-2.6 -190H2.6L4 -14Z", dark)
    fill("M-7 -26Q0 -34 7 -26Q0 -18 -7 -26ZM-6 -150Q0 -156 6 -150Q0 -144 -6 -150Z", dark)
    disc(0, -205, 17, hex("#fff0bc"))
    fill("M-13 -218Q0 -236 13 -218ZM-10 -190H10L6 -184H-6Z", dark)
    disc(0, -232, 3.4, dark)
    glow(0, -205, 100, hex("#ffd98a"), 0.55)
  }

  private def shore(fy: Double, amb: Double, midnight: Boolean): Unit = {
    val dark   = hex("#04121a")
    val k      = H / 720.0 * (if (tall) 0.74 else 1.0)
    val height = H * (if (tall) 0.1 else 0.185)
    val red    = hex("#c8303f").some
    val yellow = hex("#eab04e").some
    val people = List[(Double, Double, Option[Color], Option[Color])](
      (if (tall) 0.32 else 0.2, 1.0, none[Color], none[Color]),
      (if (tall) 0.41 else 0.243, 0.92, none[Color], red),
      (0.8, if (tall) 0.6 else 0.62, yellow, none[Color]),
      (if (tall) 0.88 else 0.835, 1.0, if (tall) none[Color] else hex("#2a6d74").some, none[Color]),
    )
    sheet(
      Lay.flat("shore", 1.7, Refresh.Still).placed(_.move(0, fy)).within(-9, H * 0.95 - 330.0 * k, W + 9.0, H * 1.05)
    ) {
      box(-9, H * 0.955, W + 18.0, H * 0.06, dark)
      box(-9, H * 0.945, W + 18.0, H * 0.012, hex("#1c4654"))
      (if (tall) List(0.12) else List(0.075, 0.915)).foreach(x => streetLamp(x * W, k))
      people.foreach {
        case (x, size, hat, scarf) =>
          People.body(pen, x * W, H * 0.957, height * size, Clothes(dark, dark, hat, scarf, 0, 1.0))
      }
    }
    solid { shapes =>
      people.foreach {
        case (x, size, _, _) =>
          val up = if (midnight) unit(0.4 + 0.6 * math.sin(amb * 2.0 + x * 20.0)) else 0.0
          People.arms(shapes, Affine.moved(0, fy), x * W, H * 0.957, height * size, dark, up, 1)
      }
    }
  }

  private def bareTree(fy: Double, amb: Double): Unit = {
    val q = H / 720.0 * 1.18
    sheet(
      Lay
        .flat("tree", 1.4, Refresh.Still)
        .placed(_.move(W * 1.005, H * 1.02 + fy).scale(q, q).turn(-0.1 + math.sin(amb * 0.6) * 0.004))
        .within(-420, -520, 420, 20)
    ) {
      c.lineCap = "round"
      c.strokeStyle = hex("#04121a").css
      branches.zip(List(22.0, 13.0, 8.0, 5.0, 3.2, 2.2, 1.5, 1.0)).foreach {
        case (path, width) =>
          c.lineWidth = width
          c.stroke(path)
      }
    }
  }

  private def birds(v: View, on: Double, amb: Double): Unit = {
    val r = Dice(4)
    (0 until 16).foreach { i =>
      val q = on * (0.4 + r.roll() * 0.45)
      val a = r.roll() * Tau
      val x = v.x(14) + math.cos(a) * q * W * 0.16 + q * W * 0.1
      val y = v.y(-68) - q * H * (0.1 + r.roll() * 0.16) + math.sin(a) * 22.0
      Birds.bird(pen, "bird", x, y, clamp(H / 700.0, 0.7, 1.5) * 1.2, amb * 15.0 + i, hex("#05161f"), 0.6, 1)
    }
  }

  private def clouds(v: View, amb: Double, drift: Double): Unit =
    List[(Int, Double, Double, Double, Double, Color, Color)](
      (1, -78, 62, 9, 0.5, hex("#1c4654"), hex("#4f8088")),
      (2, -62, 84, 9, 0.3, hex("#265662"), hex("#6b9490")),
      (3, -90, 46, 6, 0.7, hex("#1a4050"), hex("#417480")),
      (4, -46, 96, 8, 0.2, hex("#3a6a6c"), hex("#8aa690")),
    ).foreach {
      case (i, y, w, h, q, color, edge) =>
        List(0, 150).foreach { o =>
          val x = (i * 83.0 + o + amb * (0.5 + q)) % 300.0 - 150.0
          sheet(
            Lay
              .in(v, drift * q, s"cloud$i-$o", 0.5, Refresh.Still)
              .placed(_.move(x, y))
              .within(-w * 0.75, -h * 1.6, w * 0.8, h)
          )(cloud(0, 0, w, h, color, edge, i * 9 + o))
        }
    }

  def draw(t: Double, amb: Double): Unit = {
    val k     = 0.42 * inOut(seg(t, CardTime.Zoom, CardTime.Midnight - 0.3)) +
      0.03 * seg(t, CardTime.Iris, CardTime.Dive) +
      0.55 * math.pow(seg(t, CardTime.Dive, CardTime.Calendar), 2.2)
    val on    = t - CardTime.Midnight
    val still = camera(k)
    val yw    = still.y(0)
    val v     = still.moved(if (on > 0.0 && on < 0.5) math.sin(on * 60.0) * 0.1 * (1.0 - on * 2.0) else 0.0)
    val drift = (t - CardTime.London) * 0.16
    val near  = v.zoom - 1.0
    // The bus is right beside the tower when the scene opens.
    val busX  = 25.5 - (t - CardTime.London) * 2.0

    sky(H * 0.95, hex("#04121e"), hex("#0d3142"), hex("#2c6068"), hex("#86907a"), hex("#dc9c60"))
    stars(70, 41, amb, H * 0.5, 0.7)
    def fixed(key: String, dx: Double, shadow: Double): Lay = Lay.in(v, dx, key, shadow, Refresh.Still)
    sheet(fixed("moon", drift * 0.1, 0.5).within(-59, -92, -43, -77)) {
      disc(-52, -84, 6.4, hex("#fff2cc"))
      disc(-49.4, -85.6, 5.7, hex("#0f3546"))
      glow(-53, -83, 24, hex("#ffe9b0"), 0.3)
    }
    clouds(v, amb, drift)
    sheet(fixed("city", -drift * 0.3, 0.5).within(-171, -25, 191, 2))(
      city(-170, 180, 5, 19, hex("#17384a"), hex("#ffd58c"), 63, 0.34)
    )
    sheet(fixed("bridge", 0, 0.8).within(15, -17, 191, 3))(bridge())
    sheet(fixed("bus", 0, 0).placed(_.move(busX, 0)).within(-1, -18, 14, -8))(bus())
    sheet(fixed("palace", 0, 0.8).within(-115, -25, 10, 3))(palace())
    sheet(fixed("towers", 0, 0.9).within(-107, -64, -37, 2))(otherTowers())
    sheet(
      fixed("unionFlag", 0, 0.9)
        .placed(_.move(-96.3, -63.4).andThen(Affine(1, math.sin(amb * 3.0) * 0.06, 0, 1, 0, 0)))
        .within(-0.5, -0.5, 11, 6)
    )(unionFlag(10.4))
    glowIn(v.place(0), 14, -57, 20.5, hex("#ffcf7a"), 0.4 + (if (on > 0.0) 0.4 * math.exp(-on) + 0.1 else 0.0))
    sheet(fixed("tower", 0, 1.1).within(5, -104, 23, 2))(tower())
    hands(v, t)
    if (yw < H) {
      val lamps = List(48.0, 26.0, 70.0).map(x => WaterLight(still.x(x), v.scale * 5.0, hex("#ffe2a0"), 0.6))
      bands(
        yw,
        amb,
        Vector(hex("#3a6a6c"), hex("#12404c"), hex("#062029")),
        List(
          WaterLight(still.x(-52), v.scale * 100.0, hex("#eab04e"), 0.7),
          WaterLight(still.x(14), v.scale * 11.0, hex("#ffe2a0"), 0.9),
        ) ++ lamps ++
          Option.when(busX > 14.0)(WaterLight(still.x(busX + 6.0), v.scale * 10.0, hex("#e0483f"), 0.6, 2.0)).toList,
      )
    } else ()
    val fy                                                  = near * H * 0.34
    if (fy < H * 0.6) {
      shore(fy, amb, on > 0.0)
      if (tall) () else bareTree(fy, amb)
    } else ()
    if (on > 0.0) {
      soundRings(still.x(14), still.y(-57), 5, on, 0.5, 2.6, hex("#ffd68c"))(q =>
        v.scale * 6.4 + q * math.max(W, H) * 0.6
      )(q => (0.95 * math.pow(1.0 - q, 1.4), 3.6))
      birds(still, on, amb)
    } else ()
    val white                                               = seg(t, CardTime.Calendar - 0.9, CardTime.Calendar)
    if (white > 0.0) {
      shapes(_.bar(-2, -2, W + 4.0, H + 4.0, 0, hex("#fff1cf"), ease(white)))
    } else ()
  }
}

private[paint] object Birds {

  /** How many pictures the movement of the wings has. */
  private val Poses: Int = 16

  /** A bird. `p` is the moment in the movement of its wings, and `key` is the name of its kind. */
  def bird(
    pen: Pen,
    key: String,
    x: Double,
    y: Double,
    s: Double,
    p: Double,
    color: Color,
    shadow: Double,
    a: Double,
  ): Unit = {
    import pen.{c, ink}
    val pose = math.rint(p / Tau * Poses).toInt % Poses
    val f    = math.sin(pose.toDouble / Poses * Tau) * 5.0
    pen.sheet(
      Lay.flat(s"$key$pose", shadow, Refresh.Still).placed(_.move(x, y).scale(s, s)).within(-12, -8, 12, 7).fade(a)
    ) {
      ink(color)
      c.beginPath()
      c.moveTo(-11, -f)
      c.quadraticCurveTo(-5, -5.0 - f * 0.3, 0, -1)
      c.quadraticCurveTo(5, -5.0 - f * 0.3, 11, -f)
      c.quadraticCurveTo(4, -1, 0, 2)
      c.quadraticCurveTo(-4, -1, -11, -f)
      c.fill()
    }
  }
}
