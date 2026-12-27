package kevinlee.newyear.paint

import cats.syntax.all.*
import kevinlee.newyear.card.Color.{hex, mix}
import kevinlee.newyear.card.Ease.*
import kevinlee.newyear.card.{CardTime, Color, Mulberry32}
import kevinlee.newyear.sheet.*

/** Seoul: the Bosingak pavilion with its bell, the Korean flag, the banner in Hangul and N Seoul Tower. The signs stay in
  * Korean in every language.
  */
final private[paint] class Seoul(pen: Pen) {

  import pen.*

  private val ringers: BellRingers = new BellRingers(pen)

  private val Columns: List[Double] = List(-58, -40.5, -23, 23, 40.5, 58)

  /** The place and the size of each snowflake. */
  private val flakes: List[(Double, Double, Double, Double)] = {
    val (_, numbers) = Mulberry32(11).take(190 * 4)
    numbers.grouped(4).toList.collect { case List(x, y, s, p) => (x, y, 0.4 + s * 0.9, p * Tau) }
  }

  private def zoom(t: Double): Double = seg(t, CardTime.Push, CardTime.Close)

  private def column(x: Double, y: Double, h: Double): Unit =
    box(x - 1.5, y, 3, h, across(x - 1.5, x + 1.5, hex("#d0523a"), hex("#a83628"), hex("#5e1a1c")))

  private def sky(amb: Double): Unit = {
    sheet(Lay.flat("sky", 0, Refresh.Still))(
      box(-9, -9, W + 18.0, H + 18.0, down(0, H, hex("#0a1330"), hex("#1d3064"), hex("#4a5f9c"), hex("#8f9cc6")))
    )
    stars(50, 21, amb, H * 0.4, 0.6)
    (0 until 5).foreach { i =>
      val x = ((i * 311.0 + amb * 5.0) % (W * 1.4)) - W * 0.2
      val y = H * (0.1 + (i * 17 % 5) * 0.07)
      val w = W * (0.16 + (i     % 3) * 0.07)
      val h = H * 0.05
      sheet(Lay.flat(s"cloud$i", 0, Refresh.Still).placed(_.move(x, y)).within(-w, -h * 1.6, w, h))(
        cloud(0, 0, w, h, hex("#33477f"), hex("#5a70ac"), i + 60)
      )
    }
  }

  /** Namsan with N Seoul Tower. */
  private def namsan(shining: Boolean): Unit = {
    fill("M20 2Q42 -22 58 -27Q74 -31 88 -22T160 -6V2Z", hex("#1c2d5c"))
    (0 until 26).foreach { i =>
      val x = 40.0 + i * 2.3
      fill(s"M${x - 1.3} ${-20.0 - math.sin(i * 0.5) * 5.0 + math.abs(i - 11) * 0.55}l1.3 -4l1.3 4z", hex("#16244c"))
    }
    fill("M65 -28L65.4 -52H67L67.4 -28Z", hex("#9fb2dc"))
    fill("M61.4 -52H71L69.2 -59H63.2Z", hex("#c4d2ee"))
    box(62.3, -56, 7.8, 1.3, hex("#7fe3ff"))
    round(63.6, -61, 5.2, 2.4, 0.5, hex("#9fb2dc"))
    box(65.7, -77, 1, 17, hex("#d0606e"))
    disc(66.2, -77.4, 0.8, if (shining) hex("#ff5a4d") else hex("#7a2a35"))
    glow(66.2, -55, 15, hex("#7fd6ff"), 0.5)
  }

  private def houses(): Unit = {
    city(-160, -62, 14, 44, hex("#172650"), hex("#ffd58c"), 14, 0.34)
    city(74, 170, 10, 28, hex("#172650"), hex("#ffd58c"), 31, 0.34)
    city(-60, 60, 12, 30, hex("#1c2e5e"), hex("#ffd58c"), 44, 0.34)
    List(-90.0, -84.6, -79.2).foreach(x => box(x, -46, 3, 46, hex("#22366c")))
    steps(-44, -4, 2.6)(y => box(-89.6, y, 13, 0.8, "#6f8cc455"))
    box(-86, -54, 6, 8, hex("#1a2a56"))
    round(-92.4, -61, 18.4, 6.6, 3, hex("#2b4280"))
    (0 until 7).foreach(i => box(-90.0 + i * 2.1, -59, 1.4, 2.4, hex("#ffd58c")))
  }

  private def ground(): Unit = {
    box(-300, -2, 600, 100, down(-3, 34, hex("#eef3fc"), hex("#9fb0d8")))
    fill("M-66 0V-5.4H66V0Z", hex("#a4aac2"))
    steps(-66, 66, 7.4)(x => box(x, -4.6, 0.25, 4.6, hex("#868da8")))
    box(-67, -6.2, 134, 1.3, Color.White)
    fill("M-10 .6L-7.4 -5.4H7.4L10 .6Z", hex("#c4cade"))
    (0 until 4).foreach(i => box(-9.4 + i * 0.6, -0.6 - i * 1.4, 18.8 - i * 1.2, 0.35, hex("#8089a6")))
  }

  private def groundFloor(): Unit = {
    box(-60, -19.4, 120, 13.6, hex("#2a1420"))
    glow(0, -12, 46, hex("#ff9d4d"), 0.3)
    Columns.foreach(column(_, -19.4, 13.6))
    Columns.foreach(x => round(x - 2.1, -7, 4.2, 1.4, 0.3, hex("#b9bfd2")))
  }

  private def banner(): Unit = {
    round(-37.4, -17.8, 74.8, 8, 0.3, hex("#fffaf0"))
    box(-37.4, -17.8, 74.8, 0.75, hex("#cd2e3a"))
    box(-37.4, -10.5, 74.8, 0.75, hex("#0047a0"))
    text("서울 보신각 제야의 종", 0, -12.1, 6.3, hex("#1f1a2e"), CardFonts.Sign, 400)
  }

  /** The room of the bell, with warm light. */
  private def bellRoom(): Unit = {
    box(-61, -49, 122, 28, hex("#3a1a1c"))
    saved {
      c.beginPath()
      c.rect(-60.5, -49, 121, 28)
      c.clip()
      box(-61, -49, 122, 28, down(-49, -21, hex("#6b2f20"), hex("#a8552c"), hex("#7c3823")))
      (-9 until 10).foreach(i => box(i * 6.6 - 0.15, -48, 0.3, 27, hex("#4a201c")))
      List(-41.0, -28.0).foreach(y => box(-61, y, 122, 0.5, hex("#4a201c")))
      oval(4, -34, 27, 17, hex("#d98038"))
      oval(4, -34, 19, 12.5, hex("#f0a24a"))
    }
  }

  private def bell(): Unit = {
    val body =
      "M-7.4 17.8C-7.2 16.9 -7.1 16.6 -7.1 15.6C-7.2 11 -6.8 5 -5.2 2.2C-4 .4 -2 0 0 0C2 0 4 .4 5.2 2.2C6.8 5 7.2 11 7.1 15.6C7.1 16.6 7.2 16.9 7.4 17.8Z"
    val gold = hex("#d8cc94")
    box(-0.55, -4.6, 1.1, 3.2, hex("#46534a"))
    fill(
      "M-2.2 .4C-3.4 -1.6 -1.4 -2.8 0 -1.6C1.4 -2.8 3.4 -1.6 2.2 .4C1.4 2.6 -1.4 2.6 -2.2 .4ZM-.9 .2C-.8 1.2 .8 1.2 .9 .2C.7 -.7 -.7 -.7 -.9 .2Z",
      hex("#5d6e58"),
    )
    c.translate(0, 1.7)
    fill(
      body,
      across(
        -7.2,
        7.2,
        hex("#e8b870"),
        hex("#9a9468"),
        hex("#5f7562"),
        hex("#3d5148"),
        hex("#26332f"),
        hex("#4a5c50"),
      ),
    )
    saved {
      c.clip(path(body))
      box(-8, 2.1, 16, 1.8, hex("#a8a070"))
      box(-8, 15.1, 16, 1.9, hex("#a8a070"))
      steps(-7, 8, 1.15) { x =>
        disc(x, 3, 0.36, hex("#3a4741"))
        disc(x, 16.05, 0.4, hex("#3a4741"))
      }
      List(1.9, 4.05, 14.9, 17.1).foreach(y => box(-8, y, 16, 0.16, gold))
      c.translate(1.2, 9)
      // The flame and the clouds of the relief.
      line(
        "M0 -3.6C2.3 -1.5 2.9 .6 1.8 2.4C.9 3.5 -.9 3.5 -1.8 2.4C-2.9 .5 -1.2 -.1 -.7 -1.5C.1 -1 .4 -2.1 0 -3.6ZM0 -.2C1 .6 1 1.6 0 2.1C-1 1.6 -.7 .6 0 -.2Z",
        gold,
        0.24,
      )
      bothSides { m =>
        List(0.0, 1.7).foreach { q =>
          saved {
            c.scale(m, 1)
            line(s"M2.5 ${3.0 + q * 0.3}q${1.6 + q} .4 ${1.9 + q} -1.2q-.3 -1 -1.1 -.6", gold, 0.21)
          }
        }
      }
    }
    // The seat that the log strikes.
    disc(-5.1, 12.9, 1.6, hex("#b8ae78"))
    (0 until 8).foreach { i =>
      disc(-5.1 + math.cos(i * Tau / 8.0) * 1.02, 12.9 + math.sin(i * Tau / 8.0) * 1.02, 0.34, hex("#5a685a"))
    }
    disc(-5.1, 12.9, 0.5, hex("#5a685a"))
  }

  /** The bell, the log and the 3 people who swing it. */
  private def ringing(t: Double, amb: Double, v: View, hit: Double): Unit = {
    val swing                               = CardTime.logSwing(t) * 2.6
    val logTop                              = -30.9
    // The ropes hang from the beam, so they are straight at the top.
    def ropeX(x: Double, y: Double): Double = x + swing * (y + 48.0) / (logTop + 48.0)
    val (farRope, monkRope)                 = (-14.3, -0.6)
    // The heights of the hands of the monk on the rope.
    val (high, low)                         = (-35.3, -33.1)
    val young                               = List(-17.8 -> YoungPerson.Man, -11.2 -> YoungPerson.Woman)

    val hanging = v
      .place(0)
      .move(11.7, -44.3)
      .turn(if (hit > 0.0) math.sin(hit * 5.0) * 0.012 * math.exp(-hit * 0.8) else 0.0)
    sheet(Lay.flat("bell", 0.9, Refresh.Still).placed(_ => hanging).within(-8, -5, 8, 20))(bell())
    if (hit > 0.0) glowIn(hanging, -5.1, 14.6, 17, hex("#ffd38a"), 0.9 * math.exp(-hit * 1.6)) else ()

    // The bodies follow the log by a part of its way, and the chip moves them. Only the arms change, so a new picture of the
    // people is necessary only when the hands are about 1 pixel away from the log.
    val step = math.rint(swing * v.scale * D / 3.0)
    val body = swing * BellRingers.Follow
    young.foreach {
      case (x, who) =>
        val wink = ringers.winks(who, amb)
        sheet(
          Lay
            .in(v, body, who.toString, 0.65, Refresh.Near(if (wink) step + 0.5 else step, 8.0))
            .within(x - 9.0, -46, x + 9.0, -20)
        )(ringers.young(x, -23.4, swing, who, wink))
    }
    val wink = ringers.monkWinks(amb)
    sheet(
      Lay.in(v, body, "monk", 0.7, Refresh.Near(if (wink) step + 0.5 else step, 8.0)).within(-14.5, -46, 7, -20)
    )(ringers.monk(-5.2, -23.4, swing, ropeX(monkRope, high), ropeX(monkRope, low), wink))

    // The ropes lean to the side, so the picture of the straight ropes leans.
    val lean = swing / (logTop + 48.0)
    sheet(
      Lay
        .in(v, 0, "ropes", 0.6, Refresh.Still)
        .placed(_.andThen(Affine(1, 0, lean, 1, lean * 48.0, 0)))
        .within(-15.5, -49, 1, -30)
    ) {
      c.lineCap = "round"
      List(farRope, monkRope).foreach { x =>
        val rope = s"M$x -48V${logTop + 0.4}"
        line(rope, hex("#c9c4b8"), 1.05)
        line(rope, hex("#fbf8f0"), 0.8)
        c.strokeStyle = hex("#d5cfc0").css
        c.lineWidth = 0.16
        c.beginPath()
        (1 until 17).foreach { n =>
          val y = -48.0 + n * 1.04
          c.moveTo(x - 0.38, y + 0.25)
          c.lineTo(x + 0.38, y - 0.25)
        }
        c.stroke()
      }
    }
    sheet(
      Lay.in(v, swing, "log", 0.8, Refresh.Still).within(-22, logTop - 1.0, 4, logTop + 5.0)
    ) {
      round(
        -20.6,
        logTop,
        22.7,
        3.7,
        1.4,
        down(logTop, logTop + 3.7, hex("#f0c488"), hex("#c48a4c"), hex("#7c4a26")),
      )
      line(
        s"M-19 ${logTop + 1.4}h2.4M-11.6 ${logTop + 2.3}h7M-9 ${logTop + 1.2}h4",
        hex("#a8743c"),
        0.17,
      )
      box(0.9, logTop, 0.75, 3.7, hex("#5e3319"))
      // The ropes go around the log.
      List(farRope, monkRope).foreach { x =>
        List(-0.75, 0.12).foreach { o =>
          saved {
            c.translate(x + o, logTop)
            fill("M-.12 -.12H.82L.72 3.82H-.02Z", hex("#c9c4b8"))
            fill("M0 -.1H.7L.62 3.75H.08Z", hex("#fbf8f0"))
            line("M.1 .9L.62 .6M.1 1.8L.62 1.5M.1 2.7L.62 2.4M.1 3.5L.62 3.2", hex("#d5cfc0"), 0.14)
          }
        }
      }
    }
    sheet(
      Lay.in(v, swing, "hands", 0.45, Refresh.Still).within(-22, logTop - 1.5, -8, logTop + 2.0)
    )(young.foreach {
      case (place, _) =>
        bothSides { m =>
          val x = place + m * 1.45 - 0.85
          round(x, logTop - 0.75, 1.7, 1.8, 0.75, hex("#f3c7a0"))
          line(s"M${x + 0.55} ${logTop - 0.1}v.95M${x + 1.1} ${logTop - 0.1}v.95", hex("#d09a74"), 0.13)
        }
    })
    // The fingers of the monk around the rope.
    List(("high", high, 1.0), ("low", low, -1.0)).foreach {
      case (name, y, m) =>
        sheet(
          Lay
            .in(v, 0, name + "Fingers", 0.45, Refresh.Still)
            .placed(_.move(ropeX(monkRope, y), y).scale(m, 1))
            .within(-1.5, -1.5, 2, 1.5)
        ) {
          round(-0.62, -0.98, 1.9, 1.96, 0.8, hex("#e2ae84"))
          (0 until 4).foreach { n =>
            round(-0.86, -0.98 + n * 0.49, 1.62, 0.52, 0.26, if (n % 2 === 0) hex("#f5cea8") else hex("#f0c59c"))
          }
          line("M-.7 -.49H.62M-.7 0H.62M-.7 .49H.62", hex("#c98f68"), 0.1)
        }
    }
  }

  private def lantern(): Unit = {
    box(-0.1, -1.6, 0.2, 2, hex("#e8b65a"))
    glow(0, 3, 9, hex("#ff9a4d"), 0.5)
    round(-1.9, 0.3, 3.8, 5.4, 0.9, hex("#d8352c"))
    fill("M-1.9 3.6H1.9V4.8Q1.9 5.7 1 5.7H-1Q-1.9 5.7 -1.9 4.8Z", hex("#2456a8"))
    List(-0.7, 0.7).foreach(q => line(s"M$q .4V5.6", "#ffffff55", 0.16))
    round(-1.3, -0.2, 2.6, 0.8, 0.3, hex("#e8b65a"))
    round(-1.3, 5.4, 2.6, 0.7, 0.3, hex("#e8b65a"))
    line("M0 6V8.4", hex("#e4572e"), 0.5)
  }

  private def railing(): Unit = {
    box(-63, -21.8, 126, 3, hex("#7d2a24"))
    box(-63, -21.8, 126, 0.6, hex("#d8694a"))
    steps(-62, 62.01, 3.1)(x => box(x, -24.2, 0.55, 2.7, hex("#9a352a")))
    steps(-60.4, 62, 6.2)(x => fill(s"M${x - 1.0} -22.2q1 -2.2 2 0z", hex("#3b8a70")))
    round(-63.4, -25.2, 126.8, 1.1, 0.5, hex("#c04a34"))
    box(-63, -23.2, 126, 0.4, hex("#c04a34"))
    box(-63, -25.5, 126, 0.5, hex("#f6f9ff"))
  }

  /** The greeting: a paper scroll on the railing. It pops up with the first ring of the bell and unrolls to both sides. */
  private def scroll(t: Double, hit: Double, v: View): Unit = {
    val pop     = out(seg(t, CardTime.Strike, CardTime.Strike + 0.3))
    val half    = 0.5 + 17.0 * inOut(seg(t, CardTime.Strike + 0.2, CardTime.Strike + 1.3))
    val h       = 2.4
    val message = "새해 복 많이 받으세요."
    val shake   = if (hit > 0.0) math.sin(hit * 16.0) * 0.12 * math.exp(-hit * 3.0) else 0.0
    sheet(
      Lay
        .in(v, 0, "scroll", 0.9, Refresh.When(half))
        .placed(_.move(if (tall) -1 else 0.3, -23.1 + shake).scale(pop, pop))
        .within(-half - 2.0, -4, half + 2.0, 4)
    )(paper(half, h, message))
  }

  private def paper(half: Double, h: Double, message: String): Unit = {
    box(
      -half,
      -h,
      2.0 * half,
      2.0 * h,
      across(-half, half, hex("#f3deb2"), hex("#fff8e6"), hex("#fff8e6"), hex("#f3deb2")),
    )
    saved {
      c.beginPath()
      c.rect(-half, -h, 2.0 * half, 2.0 * h)
      c.clip()
      bothSides(m => box(-18, m * 2.0 - 0.12, 36, 0.24, hex("#d9a441")))
      c.font = s"400 4px ${CardFonts.Sign}"
      val size = math.min(4.3, 4.0 * 30.5 / c.measureText(message).width)
      text(message, 0, size * 0.33, size, hex("#b3241c"), CardFonts.Sign, 400)
    }
    bothSides { m =>
      val x = m * half
      box(x - m * 0.55 - 0.45, -h, 0.9, 2.0 * h, "#7a4a1e22")
      round(x - 0.62, -h - 0.35, 1.24, 2.0 * h + 0.7, 0.5, hex("#8a4a28"))
      round(x - 0.34, -h - 0.2, 0.4, 2.0 * h + 0.4, 0.2, hex("#c98a50"))
      bothSides(k => round(x - 0.42, k * (h + 0.62) - 0.42, 0.84, 0.84, 0.3, hex("#e0b04c")))
    }
  }

  /** The painted beams under the roof. */
  private def beams(): Unit = {
    steps(-66, 66.01, 3.3) { x =>
      round(x - 0.8, -56, 1.6, 3.2, 0.6, hex("#8a3a26"))
      disc(x, -53.6, 0.95, hex("#e8b65a"))
      disc(x, -53.6, 0.5, hex("#2d5ea8"))
    }
    steps(-62, 62.01, 3.5) { x =>
      fill(
        s"M${x - 1.4} -54.4H${x + 1.4}L${x + 0.7} -51.4H${x - 0.7}Z",
        if (x % 7.0 =!= 0.0) hex("#3b8a70") else hex("#d8694a"),
      )
    }
    box(-63, -51.6, 126, 4.2, hex("#256b58"))
    box(-63, -51.8, 126, 0.7, hex("#e8b65a"))
    box(-63, -48, 126, 0.6, hex("#e4572e"))
    steps(-60, 60.01, 5) { x =>
      disc(x, -49.7, 1.35, hex("#e4572e"))
      disc(x, -49.7, 0.92, hex("#fff0d6"))
      disc(x, -49.7, 0.5, hex("#2d5ea8"))
      box(x + 2.05, -50.8, 0.9, 2.2, hex("#7fd0b0"))
    }
  }

  private def roof(): Unit = {
    val shape =
      "M-77 -56.6Q-58 -54.8 -46 -65Q-39 -71 -36 -78H36Q39 -71 46 -65Q58 -54.8 77 -56.6Q67 -51 52 -52.4H-52Q-67 -51 -77 -56.6Z"
    fill(shape, down(-78, -52, hex("#6d7cab"), hex("#3c4872"), hex("#28315a")))
    saved {
      c.clip(path(shape))
      (-30 to 30).foreach { i =>
        val a = i / 30.0
        line(s"M${a * 36.0} -79Q${a * 42.0} -64 ${a * 75.0} -51", hex("#222a4c"), 0.42)
        line(s"M${a * 36.0 + 0.6} -79Q${a * 42.0 + 0.7} -64 ${a * 75.0 + 1.1} -51", hex("#8492bf"), 0.3)
      }
      fill("M-42 -80H42V-75Q34 -72 26 -74.4T8 -73.4T-10 -74.6T-28 -73.2T-42 -74.4Z", Color.White)
      fill(
        "M-78 -57Q-58 -55.4 -46 -66Q-50 -60 -54 -58T-62 -53.8L-78 -54ZM78 -57Q58 -55.4 46 -66Q50 -60 54 -58T62 -53.8L78 -54Z",
        Color.White,
      )
      (0 until 16).foreach(i => oval(-44.0 + i * 5.9, -53.4 - (i % 3) * 0.3, 3.4, 1.1, Color.White))
    }
    line("M-77 -56.6Q-67 -51 -52 -52.4H52Q67 -51 77 -56.6", hex("#dfe7f8"), 0.7)
    round(-37.6, -80, 75.2, 2.6, 0.8, hex("#f4f7ff"))
    box(-37, -78, 74, 0.6, hex("#8a97c0"))
    bothSides { m =>
      saved {
        c.scale(m, 1)
        fill("M35.4 -77.6V-81.4Q36.4 -84.4 40 -83.6Q38.4 -82 39.8 -77.6Z", hex("#4b567e"))
        fill("M35.6 -82.2Q37 -84.8 40 -83.6Q38 -83.2 37 -81.8Z", Color.White)
      }
    }
  }

  /** The name of the pavilion. People read it from right to left. */
  private def sign(): Unit = {
    round(-11, -60, 22, 8.6, 0.5, hex("#e8b65a"))
    box(-10, -59, 20, 6.6, hex("#12332c"))
    text("閣信普", 0, -53.35, 6, hex("#ffd77a"), CardFonts.Serif, 700)
  }

  private def koreanFlag(amb: Double): Unit = {
    box(-71.3, -53, 0.9, 54, hex("#e6ebf6"))
    disc(-70.9, -53.5, 1, hex("#e8b65a"))
    val parts  = 34
    val width  = 23.0
    val height = width * 2.0 / 3.0
    (0 until parts).foreach { i =>
      val q = i / parts.toDouble
      val y = -52.0 + math.sin(q * 5.4 - amb * 4.0) * 1.05 * q
      drawFlag(-70.6 + q * width, y, width / parts + 0.06, height, q, parts)
      box(
        -70.6 + q * width,
        y,
        width / parts + 0.05,
        height,
        s"rgba(20,30,70,${0.09 + 0.09 * math.sin(q * 5.4 - amb * 4.0 + 1.0)})",
      )
    }
  }

  /** The crowd in front of the pavilion, some of them with a phone. */
  private def crowd(amb: Double, cheering: Boolean): Unit = {
    val r     = Dice(8)
    val coats = Vector(hex("#1b2856"), hex("#2a3263"), hex("#3a2a55"), hex("#54283c"), hex("#1f4654"))
    val hats  = Vector(hex("#c93a2c"), hex("#e8b65a"), hex("#f3f6fc"), hex("#2f7a63"), hex("#5b7cbc"))
    (0 until 40).foreach { i =>
      val x     = -112.0 + i * 5.7 + r.roll() * 2.6
      val y     = 14.0 + r.roll() * 2.5 - math.abs(math.sin(amb * 1.6 + i)) * 0.3
      val h     = 11.0 + r.roll() * 1.6
      val phone = i % 6 === 2
      val up    = if (cheering && i % 3 === 0) 0.9 else if (phone) 0.55 else 0.0
      People.person(
        pen,
        x,
        y,
        h,
        Clothes(
          coats(i % 5),
          hex("#1a1420"),
          Option.when(i % 3 =!= 0)(hats(i * 7 % 5)),
          Option.when(i % 2 =!= 0)(hats(i * 3 % 5)),
          up,
          1.0,
        ),
      )
      if (phone) {
        round(x + 2.6, -2.2, 1.6, 2.5, 0.2, hex("#dff0ff"))
        glow(x + 3.4, -1, 5, hex("#9fd0ff"), 0.45)
      } else ()
    }
  }

  private def nearCrowd(): Unit = {
    val r     = Dice(81)
    val coats = Vector(hex("#0e1738"), hex("#141d44"), hex("#1d1838"))
    val hats  = Vector(hex("#8c2c26"), hex("#b8904a"), hex("#2c5f52"), hex("#8a97c0"))
    (0 until 17).foreach { i =>
      val x = -112.0 + i * 13.6 + r.roll() * 5.0
      val y = 34.0 + r.roll() * 3.0
      val h = 23.0 + r.roll() * 2.4
      People.person(
        pen,
        x,
        y,
        h,
        Clothes(
          coats(i % 3),
          hex("#0b0f24"),
          Option.when(i % 2 =!= 0)(hats(i % 4)),
          Option.when(i % 3 =!= 0)(hats((i + 1) % 4)),
          0.0,
          1.0,
        ),
      )
    }
    box(-240, 33, 480, 80, hex("#0e1738"))
  }

  /** The people at the bottom of a tall picture. */
  private def nearestCrowd(): Unit = {
    val r     = Dice(83)
    val coats = Vector(hex("#26346e"), hex("#3c2c5c"), hex("#5c2c40"), hex("#23505a"))
    (0 until 9).foreach { i =>
      val x   = -92.0 + i * 23.0 + r.roll() * 7.0
      val y   = 76.0 + r.roll() * 4.0
      val h   = 52.0 + r.roll() * 4.0
      val hat =
        if (i % 3 === 1) hex("#c93a2c").some else if (i % 3 === 2) hex("#7d90c4").some else none[Color]
      People.person(
        pen,
        x,
        y,
        h,
        Clothes(coats(i % 4), hex("#141022"), hat, Option.when(i % 2 =!= 0)(hex("#e8b65a")), 0.0, 1.0),
      )
    }
  }

  /** A pine tree with snow, near the camera. */
  private def pine(): Unit = {
    val trunk = hex("#5c3b30")
    c.lineCap = "round"
    line("M30 60Q-60 70 -130 116Q-190 150 -262 140", trunk, 17)
    line("M-90 92Q-140 60 -196 62M-160 134Q-190 176 -236 196", trunk, 9)
    List[(Double, Double, Double)](
      (-20, 34, 70),
      (-96, 52, 62),
      (-176, 42, 58),
      (-226, 60, 40),
      (-140, 98, 64),
      (-206, 122, 54),
      (-262, 130, 44),
      (-214, 178, 50),
      (-60, 96, 54),
      (-252, 200, 34),
    ).zipWithIndex.foreach {
      case ((x, y, w), i) =>
        def heap(f: Color, dx: Double, dy: Double, width: Double, height: Double, seed: Int): Unit = {
          ink(f)
          bump(x + dx, y + dy, width, height, seed)
          c.fill()
        }
        heap(hex("#123a35"), 0, 12, w * 1.9, w * 0.52, i + 5)
        heap(hex("#23604f"), -3, 4, w * 1.75, w * 0.42, i + 25)
        (-4 until 5).foreach { n =>
          line(s"M${x + n * w * 0.17} ${y + 8.0}l${n * 1.5} ${9 + (n * n) % 5}", hex("#2f7a63"), 1.8)
        }
        heap(Color.White, -2, -w * 0.06, w * 1.42, w * 0.3, i + 45)
        heap(hex("#d3def2"), w * 0.16, w * 0.02, w, w * 0.12, i + 65)
    }
  }

  def draw(t: Double, amb: Double): Unit = {
    val k      = inOut(zoom(t)) * 0.985 + 0.015 * seg(t, CardTime.Seoul, CardTime.London)
    val still  = view(
      Shot(
        if (tall) 150 else 134,
        100,
        if (tall) 0.76 else 0.87,
        k,
        if (tall) -1 else 0.3,
        -35.7,
        s => math.min(H / 33.0, W / 43.0) / s,
      )
    )
    val hit    = CardTime.sinceHit(t)
    // The ring of the bell shakes the camera a little, but not the rings of the sound.
    val shake  = if (hit > 0.0 && hit < 0.5) math.sin(hit * 70.0) * 0.14 * (1.0 - hit * 2.0) else 0.0
    val v      = still.moved(shake)
    val drift  = (t - CardTime.Seoul) * 0.14
    val nearer = v.zoom - 1.0

    sky(amb)
    val shining                                                               = math.sin(amb * 3.0) > 0.0
    def changing(key: String, dx: Double, shadow: Double, state: Double): Lay =
      Lay.in(v, dx, key, shadow, Refresh.When(state))
    def fixed(key: String, dx: Double, shadow: Double): Lay                   = changing(key, dx, shadow, 0)
    sheet(
      changing("namsan", -drift * 0.3 + (if (tall) 0.0 else 17.0), 0.5, if (shining) 1 else 0).within(19, -80, 161, 3)
    )(namsan(shining))
    sheet(fixed("houses", -drift * 0.15, 0.6).within(-161, -70, 181, 2))(houses())
    sheet(fixed("ground", 0, 0.7).within(-300, -7, 300, 98))(ground())
    sheet(fixed("groundFloor", 0, 0.6).within(-61, -20, 61, -5))(groundFloor())
    sheet(fixed("banner", 0, 0.5).within(-38, -18.5, 38, -9))(banner())
    sheet(fixed("bellRoom", 0, 0.3).within(-61, -50, 61, -20))(bellRoom())
    ringing(t, amb, v, hit)
    sheet(fixed("columns", 0, 0.9).within(-60, -50, 60, -20))(Columns.foreach(column(_, -49, 28)))
    List(-49.3, -31.8, 31.8, 49.3).foreach { x =>
      sheet(
        fixed(s"lantern$x", 0, 0.9)
          .placed(_.move(x, -46).turn(math.sin(amb * 1.1 + x) * 0.05).scale(0.92, 0.92))
          .within(-2.5, -2, 2.5, 9)
      )(lantern())
    }
    sheet(fixed("railing", 0, 0.8).within(-64, -26, 64, -18))(railing())
    if (t > CardTime.Strike) scroll(t, hit, v) else ()
    sheet(fixed("beams", 0, 0.9).within(-68, -57, 68, -47))(beams())
    sheet(fixed("roof", 0, 1.2).within(-79, -86, 79, -50))(roof())
    sheet(fixed("sign", 0, 0.6).within(-12, -61, 12, -51))(sign())
    sheet(
      Lay.in(v, 0, "flag", 0.9, Refresh.Every(1.0 / 40.0)).within(-73, -56, -45, 2)
    )(koreanFlag(amb))
    // The arms go up at once when the bell rings, so the 2 crowds are 2 sheets.
    val cheering                                                              = hit > 0.0 && hit < 2.4
    sheet(
      Lay
        .in(v, drift * 0.35, if (cheering) "cheeringCrowd" else "crowd", 1, Refresh.Every(1.0 / 20.0))
        .within(-125, -7, 125, 19)
    )(crowd(amb, cheering))
    sheet(fixed("nearCrowd", drift * 0.7, 1.6).within(-240, 3, 240, 113))(nearCrowd())
    if (tall) sheet(fixed("nearestCrowd", drift, 1.8).within(-115, 12, 115, 90))(nearestCrowd()) else ()
    val large = math.min(W, H * 1.3) / 900.0 * (1.0 + nearer * 0.5)
    sheet(
      Lay
        .flat("pine", 1.8, Refresh.Still)
        .placed(
          _.move(W + nearer * W * 0.22, -nearer * H * 0.1).scale(large, large).turn(math.sin(amb * 0.7) * 0.006)
        )
        .within(-340, -30, 100, 250)
    )(pine())
    List(CardTime.Strike, CardTime.Strike2).map(t - _).filter(_ > 0.0).foreach { age =>
      soundRings(still.x(10), still.y(-31.4), 6, age, 0.42, 2.8, hex("#ffd88a"))(q =>
        lerp(v.scale * 7.0, math.hypot(W, H) * 0.75, q)
      )(q => (0.95 * math.pow(1.0 - q, 1.3), lerp(5.0, 1.8, q)))
    }
  }

  /** The last sparks of Sydney fall and become the snow of Seoul. */
  def snow(t: Double, amb: Double, a: Double): Unit =
    if (a <= 0.0) ()
    else
      shapes { shapes =>
        val color = mix(hex("#ffb347"), Color.White, seg(t, CardTime.Seoul + 0.2, CardTime.Seoul + 2.0))
        val z     = (1.0 + 1.1 * ease(zoom(t))) * math.max(1.0, H / 700.0)
        val low   = 0.4 * math.min(W, H * 1.4) / 900.0
        val dark  = hex("#06061e")
        val spots = flakes.map {
          case (x, y, s, p) =>
            val yy = ((y * 1.1 + amb * 0.04 * (s + 0.5))             % 1.1 - 0.05) * H
            val xx = ((x + math.sin(amb * 0.6 * s + p) * 0.02 + 1.0) % 1.0) * W
            (xx, yy, s, p, a * unit(s + 0.1) * (0.95 - 0.5 * zoom(t)))
        }
        spots.foreach {
          case (x, y, s, _, show) =>
            shapes.shade(x + 3.2 * low, y + 5.5 * low, s * 1.75 * z, 9.0 * low, dark, show * 0.4)
        }
        spots.foreach {
          case (x, y, s, p, show) =>
            if (s > 0.95 && t > CardTime.Seoul + 1.4) {
              val q = s * 3.6 * z
              (0 until 3).foreach { i =>
                val e = i * Tau / 6.0 + p + amb * 0.2
                shapes.line(
                  x - math.cos(e) * q,
                  y - math.sin(e) * q,
                  x + math.cos(e) * q,
                  y + math.sin(e) * q,
                  0.9 * z,
                  round = true,
                  color,
                  show,
                )
              }
            } else shapes.disc(x, y, s * 1.75 * z, color, show)
        }
      }
}
