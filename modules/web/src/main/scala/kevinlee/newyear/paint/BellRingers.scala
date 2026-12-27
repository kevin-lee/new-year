package kevinlee.newyear.paint

import kevinlee.newyear.card.Color
import kevinlee.newyear.card.Color.hex

private[paint] enum YoungPerson {
  case Man
  case Woman
}

/** The 3 people at the bell. The monk is a Korean one: a grey jangsam (장삼) with wide sleeves, and the red-brown gasa (가사)
  * over the left shoulder. The young man and the young woman wear ordinary winter clothes. All 3 stand behind the log and
  * hold it or its rope.
  */
final private[paint] class BellRingers(pen: Pen) {

  import pen.*

  private def isMan(who: YoungPerson): Boolean = who match {
    case YoungPerson.Man => true
    case YoungPerson.Woman => false
  }

  private def coatOf(who: YoungPerson): (Color, Color, Color) = who match {
    case YoungPerson.Man => (hex("#4f82d2"), hex("#3059a8"), hex("#1e3b7a"))
    case YoungPerson.Woman => (hex("#fbb4c0"), hex("#ec8499"), hex("#c65f7a"))
  }

  def winks(who: YoungPerson, amb: Double): Boolean = math.sin(amb * 0.85 + (if (isMan(who)) 2.3 else 4.1)) > 0.975

  def monkWinks(amb: Double): Boolean = math.sin(amb * 0.8 + 1.0) > 0.97

  /** Someone who holds the log with both hands. `dx` is how far the log is from its place at rest. The sheet moves with the
    * body, see [[BellRingers.Follow]].
    */
  def young(px: Double, py: Double, dx: Double, who: YoungPerson, wink: Boolean): Unit = {
    val man                      = isMan(who)
    val q                        = if (man) 1.56 else 1.53
    val b                        = dx * BellRingers.Follow / q
    val (light, middle, shade)   = coatOf(who)
    val dark                     = if (man) hex("#183063") else hex("#a84a66")
    val edge                     = if (man) hex("#86aee8") else hex("#ffd9de")
    val hair                     = if (man) hex("#2f2421") else hex("#5a3628")
    val shine                    = if (man) hex("#5a463e") else hex("#8d5d45")
    def handX(m: Double): Double = (m * 1.45 + dx) / q - b
    val handY                    = (-30.8 - py) / q

    c.translate(px, py)
    c.scale(q, q)
    c.lineCap = "round"
    c.lineJoin = "round"
    bothSides { m =>
      fill(
        s"M${m * 0.95 - 0.86} -1.8H${m * 0.95 + 0.86}L${m * 0.92 + 0.7} 1.4H${m * 0.92 - 0.7}Z",
        if (man) hex("#2d2f3c") else hex("#7fa0cc"),
      )
    }
    if (man) fill("M-2.35 -7.1C-3 -9.2 -1.9 -9.9 0 -9.7C1.9 -9.9 3 -9.2 2.35 -7.1Z", hex("#d99a2c"))
    else fill("M-1.75 -11.8C-2.8 -9.8 -2.9 -8.2 -2.5 -6.6L2.5 -6.6C2.9 -8.2 2.8 -9.8 1.75 -11.8Z", hex("#462a20"))
    fill(
      "M-2.6 -7.6C-1.8 -8.6 1.8 -8.6 2.6 -7.6C3.35 -6.6 3 -5.9 3.2 -5.2C3.5 -4 3.2 -3.2 3.35 -2.6C3.5 -1.9 3.3 -1.5 3.05 -1.1Q0 -.6 -3.05 -1.1C-3.3 -1.5 -3.5 -1.9 -3.35 -2.6C-3.2 -3.2 -3.5 -4 -3.2 -5.2C-3 -5.9 -3.35 -6.6 -2.6 -7.6Z",
      across(-3.4, 3.4, light, middle, shade),
    )
    line("M-3.05 -5.85Q0 -5.1 3.05 -5.85M-3.25 -2.75Q0 -2.05 3.25 -2.75", dark, 0.15)
    line("M-2.8 -5.5Q-1.4 -5.15 -.4 -5.08M-3 -2.4Q-1.5 -2.02 -.4 -1.95", edge, 0.13)
    line("M.32 -7.6L.36 -.85", if (man) hex("#dfe8f6") else hex("#fff3f0"), 0.15)
    if (man) hoodie(dark) else scarf()
    face(man, wink, hair, shine)
    // Both arms go to the hands on the log.
    bothSides { m =>
      val sleeve =
        s"M${m * 2.1} -6.8Q${m * 3.15 + (handX(m) - m) * 0.2} -5.35 ${handX(m)} ${handY + 0.1}"
      lineNow(sleeve, dark, 1.98)
      lineNow(sleeve, if (m < 0.0) light else middle, 1.68)
      line(s"M${m * 1.75} -5.75L${m * 3.25} -6.2M${m * 1.5} -4.95L${m * 2.75} -4.72", dark, 0.14)
    }
    if (man) () else longHair(hair, shine)
  }

  private def hoodie(dark: Color): Unit = {
    fill("M-1.35 -8.7L.3 -5.7L1.75 -8.7Z", hex("#f0b640"))
    fill("M-1.6 -9.05Q.15 -7.5 1.75 -9.05L1.6 -8.1Q.15 -6.7 -1.45 -8.1Z", hex("#d99a2c"))
    line("M-.35 -7.5L-.25 -6.2M.8 -7.5L.75 -6.2", hex("#fff6e2"), 0.16)
    line("M-1.5 -8.6L.3 -5.6L1.85 -8.6", dark, 0.17)
  }

  private def scarf(): Unit = {
    fill("M.55 -7.5L1.95 -7.2L2.05 -4.5L.8 -4.5Z", hex("#fff4e4"))
    line("M1 -7L1.12 -4.7M1.5 -6.9L1.62 -4.7", hex("#e3cfae"), 0.14)
    fill("M-1.75 -9.1Q.1 -8 1.85 -9.1L2.15 -7.7Q.15 -6.1 -2.05 -7.7Z", hex("#fff4e4"))
    line(
      "M-1.85 -8.35Q.1 -7.1 1.95 -8.35M-1.9 -7.75Q.1 -6.5 1.9 -7.75M-1.2 -8.6L-1.35 -7.4M-.4 -8.3L-.5 -6.95M.5 -8.3L.55 -6.95M1.25 -8.6L1.4 -7.4",
      hex("#e3cfae"),
      0.13,
    )
  }

  private def face(man: Boolean, wink: Boolean, hair: Color, shine: Color): Unit = saved {
    val dark = hex("#33201f")
    c.translate(0, -10.55)
    if (man) {
      disc(-1.56, 0.42, 0.34, hex("#ebbc94"))
      disc(-1.56, 0.42, 0.16, hex("#d6a07a"))
    } else ()
    fill(
      "M-1.56 0C-1.66 -2.5 1.66 -2.5 1.56 0C1.52 1.05 .85 1.8 .08 1.8C-.75 1.8 -1.52 1.05 -1.56 0Z",
      if (man) hex("#f7d0a8") else hex("#fcdcbe"),
    )
    oval(-0.5, 0.82, 0.36, 0.21, "#f7938c88")
    oval(1.26, 0.82, 0.25, 0.2, "#f7938c88")
    List(0.02, 1.02).foreach { x =>
      if (wink) line(s"M${x - 0.22} .3Q$x .42 ${x + 0.22} .3", dark, 0.15)
      else {
        oval(x, 0.26, 0.185, 0.25, dark)
        disc(x + 0.07, 0.16, 0.075, Color.White)
        if (man) ()
        else {
          val m = if (x < 0.5) 1.0 else -1.0
          line(s"M${x + m * 0.2} .06Q$x -.06 ${x - m * 0.22} .12L${x - m * 0.33} .06", dark, 0.1)
        }
      }
    }
    line("M.6 .56Q.72 .72 .54 .76", hex("#d79a74"), 0.11)
    if (man) {
      fill("M.14 1.04Q.56 1.14 1 1.02Q.9 1.5 .55 1.5Q.22 1.48 .14 1.04Z", hex("#a03c3a"))
      fill("M.2 1.08Q.56 1.16 .94 1.06L.9 1.2Q.56 1.28 .25 1.2Z", Color.White)
      // A short fringe. All the lines go down, because a line across the hair looks like a headband.
      fill(
        "M-1.52 .3C-2.25 -1.1 -2.1 -2.75 -.5 -2.85C-.1 -3.35 .7 -3.3 .95 -2.98C2 -2.95 2.3 -1.5 1.72 -.05Q1.7 -.6 1.48 -.95Q1.36 -.5 1 -.22Q1.06 -.65 .88 -.95Q.62 -.42 .16 -.16Q.26 -.6 .1 -.92Q-.2 -.36 -.7 -.12Q-.58 -.55 -.72 -.86Q-1.06 -.42 -1.2 -.02L-1.3 .34Z",
        hair,
      )
      line(
        "M.35 -2.55Q.62 -1.8 .4 -1.05M-.45 -2.4Q-.35 -1.7 -.62 -.95M1.15 -2.3Q1.45 -1.7 1.32 -1.1M-1.2 -2Q-1.4 -1.4 -1.35 -.7",
        shine,
        0.11,
      )
    } else {
      fill("M.2 1.04Q.56 1.12 .94 1.02Q.86 1.44 .56 1.44Q.28 1.44 .2 1.04Z", hex("#c23f50"))
      line("M.2 1.04Q.56 1.12 .94 1.02", hex("#a02f42"), 0.08)
      // A soft, full fringe.
      fill(
        "M-1.62 1.2C-2.3 -.9 -2.05 -2.85 .1 -2.88C2.15 -2.85 2.3 -.9 1.72 1.05C1.7 .5 1.68 0 1.52 -.42Q1.34 -.2 1.14 -.2Q1.12 -.5 1.02 -.74Q.92 -.3 .62 -.17Q.24 -.06 -.1 -.17Q-.1 -.5 -.2 -.78Q-.36 -.26 -.74 -.12Q-1.04 -.02 -1.26 -.16C-1.4 .3 -1.44 .7 -1.4 1.25Z",
        hair,
      )
      line("M.2 -2.6Q-.7 -2 -.95 -.6M.3 -2.6Q.05 -1.8 .15 -.6M.45 -2.6Q1.1 -1.9 1.28 -.7", shine, 0.11)
    }
  }

  /** Long, soft waves over the shoulders. */
  private def longHair(hair: Color, shine: Color): Unit = bothSides { m =>
    saved {
      c.scale(m, 1)
      fill(
        "M1.42 -11.3C2.5 -10 2.15 -8.8 2.55 -7.7C2.95 -6.7 2.3 -6 2.55 -5.1C2.35 -4.5 1.6 -4.6 1.5 -5.3C1.4 -6.2 1.85 -6.8 1.5 -7.8C1.25 -8.6 1.6 -9.2 1.36 -9.8Z",
        hair,
      )
      line("M1.8 -9.9C2.05 -9 1.8 -8.3 2.1 -7.4C2.4 -6.6 1.95 -5.9 2.1 -5.1", shine, 0.12)
    }
  }

  /** `high` and `low` are the places where the 2 hands hold the rope. */
  def monk(px: Double, py: Double, dx: Double, high: Double, low: Double, wink: Boolean): Unit = {
    val q    = 1.56
    val b    = dx * BellRingers.Follow / q
    val v    = (high - px) / q - b
    val w    = (low - px) / q - b
    val edge = hex("#7b8091")
    val fold = hex("#666b7c")
    c.translate(px, py)
    c.scale(q, q)
    c.lineCap = "round"
    c.lineJoin = "round"
    fill(
      "M-2.5 -7.7C-1.7 -8.8 1.7 -8.8 2.5 -7.7C3.1 -5 3.5 -2 3.8 1.4H-3.8C-3.5 -2 -3.1 -5 -2.5 -7.7Z",
      across(-3.8, 3.8, hex("#d3d6dd"), hex("#b3b7c2"), hex("#868b9b")),
    )
    List((-2.7, -0.5), (-1.5, -0.25), (-0.2, 0.0), (1.2, 0.25), (2.4, 0.5)).foreach {
      case (x, o) => fill(s"M$x -4.2L${x + o - 0.28} 1.4H${x + o + 0.34}Z", hex("#8f94a4"))
    }
    fill(
      "M.7 -8.75C1.8 -8.7 2.7 -8.1 3.2 -6.9L3.95 -4.4L3.7 -.2H-2.9L-3.05 -3.5C-1.5 -4.6 .1 -6.6 .7 -8.75Z",
      hex("#a84f28"),
    )
    fill("M2.3 -8.2C2.7 -7.9 3 -7.4 3.2 -6.9L3.95 -4.4L3.7 -.2H2.7Z", hex("#8f4221"))
    line("M.7 -8.75C.1 -6.6 -1.5 -4.6 -3.05 -3.5", hex("#d07a48"), 0.3)
    line(
      "M1.2 -7.4Q-.2 -4.6 -2.9 -2.7M1.9 -5.6Q.6 -3.2 -2.8 -1.4M.6 -6.4L1.3 -.5M-1.2 -4.4L-.9 -.5",
      hex("#7e361a"),
      0.13,
    )
    // The white inner collar and the collar of the jangsam.
    fill("M-.75 -9.2H1.05V-7.9L.2 -6.7L-.75 -7.9Z", hex("#eec39a"))
    line("M-1.02 -8.75L.28 -6.7L1.12 -8.6", Color.White, 0.46)
    line("M-1.42 -8.55L.42 -5.9", edge, 0.2)
    line("M-1.42 -8.55L.42 -5.9", hex("#e2e4ea"), 0.1)
    monkHead(wink)
    // Both arms go to the rope, and the wide sleeves hang down behind the log.
    fillNow(
      s"M${v + 0.2} -8.25L3.7 -7.1C4.2 -6.4 4.5 -5 4.2 -3.7C3.9 -2.8 ${v + 1.0} -2.8 ${v + 0.5} -4.4L${v + 0.1} -7Z",
      across(2.4, 5, hex("#b3b7c2"), hex("#868b9b")),
    )
    lineNow(s"M${v + 0.35} -7C${v + 0.4} -5.8 ${v + 0.6} -4.6 ${v + 1.0} -3.8", fold, 0.3)
    line("M3.55 -6.6Q3.95 -5.4 3.8 -4", edge, 0.16)
    fillNow(
      s"M-2.55 -7.7C-1.6 -8.1 -.4 -7.5 .6 -7.05L${w - 0.3} -6.85L${w - 0.15} -5.7C${w - 0.35} -4.6 ${w - 1.0} -3.4 ${w - 2.1} -2.9C${w - 3.3} -2.5 -2.8 -3.2 -3.25 -4.7C-3.45 -5.9 -3.25 -7.2 -2.55 -7.7Z",
      down(-8, -1.4, hex("#d3d6dd"), hex("#bcc0ca"), hex("#989dac")),
    )
    lineNow(s"M${w - 0.4} -6.5C${w - 0.7} -5.2 ${w - 1.2} -3.9 ${w - 1.9} -3.2", fold, 0.32)
    lineNow(
      s"M-1.9 -6.7Q-.4 -5 ${w - 2.5} -2.2M-2.7 -5.8Q-1.8 -3.8 -1 -2.6M-.5 -6.7Q.7 -5.9 ${w - 1.1} -4.8",
      hex("#8d92a2"),
      0.16,
    )
    // A short string of prayer beads at the wrist.
    (0 until 4).foreach(n => disc(w - 0.62, -6.75 + n * 0.27, 0.15, hex("#5a3420")))
  }

  private def monkHead(wink: Boolean): Unit = saved {
    c.translate(0, -10.55)
    val head = "M-1.62 .1C-1.72 -2.5 1.72 -2.5 1.62 .1C1.62 1.3 .8 1.95 0 1.95C-.8 1.95 -1.62 1.3 -1.62 .1Z"
    fill(head, hex("#f0c49b"))
    saved {
      c.clip(path(head))
      fill("M-1.9 .3C-1.5 -.9 -.9 -1.05 .2 -1.08C1 -1.08 1.5 -.7 1.9 .1V-3H-1.9Z", hex("#dcb594"))
      oval(0.35, -1.45, 0.62, 0.3, "#fff4e0aa", -0.15)
    }
    disc(-1.6, 0.35, 0.36, hex("#e6b48a"))
    disc(-1.6, 0.35, 0.17, hex("#cf9870"))
    line("M-.28 -.42Q.02 -.62 .34 -.46M.82 -.46Q1.08 -.6 1.34 -.42", hex("#5b4636"), 0.17)
    List(0.06, 1.06).foreach { x =>
      line(
        if (wink) s"M${x - 0.22} .02H${x + 0.22}" else s"M${x - 0.24} .1Q$x -.2 ${x + 0.24} .1",
        hex("#3a2320"),
        0.15,
      )
    }
    line("M.62 .18Q.78 .52 .54 .6", hex("#c98f68"), 0.13)
    line("M.18 .98Q.6 1.3 1.0 .96", hex("#a8483a"), 0.15)
    oval(-0.3, 0.62, 0.3, 0.17, "#f0a07c99")
    oval(1.26, 0.62, 0.22, 0.17, "#f0a07c99")
  }
}

private[paint] object BellRingers {

  /** How much of the way of the log the bodies go. The scene moves the whole sheet of a person by this part. */
  val Follow: Double = 0.55
}
