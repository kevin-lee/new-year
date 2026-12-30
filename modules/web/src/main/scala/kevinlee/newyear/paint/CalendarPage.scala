package kevinlee.newyear.paint

import cats.syntax.all.*
import kevinlee.newyear.card.CardYear.*
import kevinlee.newyear.card.Color.hex
import kevinlee.newyear.card.Ease.*
import kevinlee.newyear.card.{CardTime, Color, YearAnimal}
import kevinlee.newyear.i18n.CalendarTexts.*
import kevinlee.newyear.paint.Canvas2d.*
import kevinlee.newyear.sheet.*

/** The place of the calendar. `scale` is in pixels for a unit, `x` and `y` are its top, and the circle around the day is at
  * `x`, `middle` with the radius `radius`. The sun starts at this circle.
  */
final private[paint] case class CalendarPlace(scale: Double, x: Double, y: Double, middle: Double, radius: Double)

private[paint] object CalendarPlace {
  def of(width: Double, height: Double): CalendarPlace = {
    val s = math.min(height * 0.84 / 128.0, width * 0.74 / 100.0)
    CalendarPlace(s, width / 2.0, height * 0.5 - 66.0 * s, height * 0.5, 25.4 * s)
  }
}

private[paint] enum CalendarDay {
  case LastOfOldYear
  case FirstOfNewYear
}

/** A room in the morning. The last page of the old year comes off the calendar, and a pen puts a circle around the first
  * day of the new year. The places of the journey are postcards on the wall.
  */
final private[paint] class CalendarPage(pen: Pen, postcards: Vector[Canvas2d]) {

  import pen.*

  private def sheep(): Unit = {
    val wool =
      "M9 22a6 6 0 0 1-1-10a7 7 0 0 1 9-7a8 8 0 0 1 14 0a7 7 0 0 1 9 7a6 6 0 0 1-1 10a7 7 0 0 1-10 3a7 7 0 0 1-10 0a7 7 0 0 1-10-3z"
    val dark = hex("#2c211c")
    c.lineCap = "round"
    line("M13 24v8M19 26v7M30 26v7M35 24v8", dark, 2.2)
    fill(wool, Color.White)
    line(wool, dark, 1.2)
    line("M15 13a3 3 0 1 1 5 2M25 10a3 3 0 1 1 5 2M22 19a3 3 0 1 1 5 1", hex("#c9bfb4"), 1)
    fill("M41 9c5-2 9 1 9 5s-3 6-6 5s-5-6-3-10z", dark)
    fill("M42 9.4q-5 -2.4 -6 1.4q3 2 6 .4z", dark)
    disc(46.4, 12.6, 0.9, Color.White)
    fill("M35 15.6q5 5 9.6 4l-1 4.2q-6.4 0 -10.4 -4.2z", hex("#e4572e"))
    fill("M37 20l-1 8l4.4 -1l1 -6z", hex("#e4572e"))
  }

  /** The animal of the new year, 52 units wide. */
  private def animal(kind: YearAnimal): Unit = kind match {
    case YearAnimal.Sheep => sheep()
  }

  /** A text in the language of the card, in the middle of the page. A text that is too long for the page gets smaller letters. */
  private def words(content: CardContent, s: String, y: Double, size: Double, color: Color): Unit = {
    val family = content.font.stack
    c.font = s"400 ${size}px $family"
    val fit    = math.min(1.0, CalendarPage.TextWidth / c.measureText(s).width)
    c.turn(content.language.direction)
    text(s, 0, y, size * fit, color, family, 400)
  }

  private def page(day: CalendarDay, content: CardContent): Unit = {
    val texts = content.language.calendar
    val year  = content.year
    val red   = hex("#c2331f")
    val grey  = hex("#6d5b4c")
    day match {
      case CalendarDay.LastOfOldYear =>
        box(-50, 12, 100, 116, hex("#fff8e8"))
        words(content, texts.december.fill(year.old.toString), 31, 12, hex("#41352c"))
        text("31", 0, 91, 66, hex("#241c18"), CardFonts.Number, 800)
        words(content, texts.nameOf(year.lastDay), 114, 12, grey)
      case CalendarDay.FirstOfNewYear =>
        box(-50, 12, 100, 116, hex("#fffdf6"))
        words(content, texts.january.fill(year.number.toString), 31, 12, red)
        text("1", 0, 82, 47, red, CardFonts.Number, 800)
        words(content, texts.nameOf(year.firstDay), 122.5, 8.6, grey)
        saved {
          c.translate(-16, 92)
          c.scale(0.64, 0.64)
          animal(year.animal)
        }
    }
  }

  private def wall(): Unit = {
    box(-9, -9, W + 18.0, H + 18.0, down(0, H, hex("#fff3d6"), hex("#fbe2b4"), hex("#f0c98c")))
    // The light of the window.
    c.globalAlpha = 0.55
    ink(hex("#fffbea"))
    for {
      (a, b) <- List((0.0, 0.46), (0.52, 0.98))
      (p, q) <- List((0.0, 0.46), (0.54, 1.0))
    } {
      def px(across: Double, along: Double): Double = W * 0.12 + across * W * 0.62 + along * W * 0.1
      def py(across: Double, along: Double): Double = H * 0.02 + along * H * 0.86 + across * H * 0.1
      c.beginPath()
      c.moveTo(px(a, p), py(a, p))
      c.lineTo(px(b, p), py(b, p))
      c.lineTo(px(b, q), py(b, q))
      c.lineTo(px(a, q), py(a, q))
      c.fill()
    }
    c.globalAlpha = 1.0
  }

  /** The shadows of leaves in the light of the window. */
  private def leaves(amb: Double, u: Double): Unit = shapes { shapes =>
    val r = Dice(9)
    (0 until 40).foreach { i =>
      val x     = W * (0.14 + r.roll() * 0.4) + math.sin(amb * 0.8 + i * 0.6) * 9.0 * u
      val y     = H * (r.roll() * 0.5) + math.cos(amb * 0.7 + i) * 5.0 * u
      val angle = r.roll() * 3.0
      shapes.leaf(x, y, 34.0 * u, 11.0 * u, angle, hex("#9c6a34"), 0.13)
    }
  }

  private def journey(amb: Double): Unit = {
    val w      = if (tall) W * 0.27 else math.min(W * 0.19, H * 0.36)
    val h      = w * 0.667
    val places =
      if (tall) List((0.19, 0.115, -0.07), (0.5, 0.1, 0.04), (0.81, 0.118, -0.03))
      else List((0.14, 0.2, -0.07), (0.155, 0.5, 0.05), (0.135, 0.8, -0.04))
    val tapes  = List(hex("#f0a89a"), hex("#a9c9b8"), hex("#f2cd7c"))
    places.zip(tapes).zip(postcards).zipWithIndex.foreach {
      case ((((x, y, angle), tape), picture), i) =>
        sheet(
          Lay
            .flat(s"postcard$i", 0.9, Refresh.Still)
            .placed(_.move(x * W, y * H).turn(angle + math.sin(amb * 0.8 + i) * 0.006))
            .within(-w * 0.56, -h / 2.0 - w * 0.1, w * 0.56, h / 2.0 + w * 0.06)
        ) {
          box(-w / 2.0 - w * 0.035, -h / 2.0 - w * 0.035, w * 1.07, h + w * 0.07, hex("#fffdf6"))
          c.drawImage(picture.canvas, -w / 2.0, -h / 2.0, w, h)
          c.rotate(-0.04)
          box(-w * 0.13, -h / 2.0 - w * 0.075, w * 0.26, w * 0.075, tape)
        }
    }
  }

  private def pineInPot(): Unit = {
    fill("M-25 -46H25L20 0H-20Z", hex("#c8553d"))
    round(-28, -54, 56, 12, 3, hex("#d96a4e"))
    box(-4, -76, 8, 24, hex("#6b4423"))
    List[(Double, Double)]((-70, 44), (-96, 36), (-120, 27), (-142, 17)).foreach {
      case (y, w) =>
        fill(
          s"M${-w} ${y}Q0 ${y - 14.0} $w ${y}Q${w * 0.4} ${y - 14.0} 0 ${y - 46.0}Q${-w * 0.4} ${y - 14.0} ${-w} ${y}Z",
          hex("#2f6e5c"),
        )
        fill(
          s"M0 ${y - 7.0}Q${w * 0.6} ${y - 7.0} $w ${y}Q${w * 0.4} ${y - 14.0} 0 ${y - 46.0}Z",
          hex("#235548"),
        )
    }
  }

  private def cup(): Unit = {
    fill("M-22 -44H22Q24 -8 12 0H-12Q-24 -8 -22 -44Z", hex("#fffaf0"))
    c.strokeStyle = "#fffaf0"
    c.lineWidth = 6
    c.beginPath()
    c.arc(25, -26, 11, -1.4, 1.5)
    c.stroke()
    fill("M-22 -30Q0 -24 22.6 -30L22 -20Q0 -14 -22.6 -20Z", hex("#2d5ea8"))
    oval(0, -44, 22, 5, hex("#8a5630"))
  }

  /** The steam of the cup, in the units of the cup. */
  private def steam(place: Affine, amb: Double): Unit = shapes { shapes =>
    (0 until 3).foreach { i =>
      val s                                  = (amb * 0.3 + i / 3.0) % 1.0
      val x                                  = i * 8.0 - 8.0
      val y                                  = -52.0 - s * 34.0
      val p                                  = math.sin(amb + i) * 8.0
      def point(k: Double): (Double, Double) = {
        val n        = 1.0 - k
        val (a, b)   = (3.0 * n * n * k, 3.0 * n * k * k)
        val (px, py) = (x + (a - b) * p, y + (n * n * n - k * k * k) * 14.0 + a * 6.0 - b * 4.0)
        (place.x(px, py), place.y(px, py))
      }
      (0 until 10).foreach { j =>
        val ((x0, y0), (x1, y1)) = (point(j / 10.0), point((j + 1) / 10.0))
        shapes.line(x0, y0, x1, y1, 4.0 * place.size, round = false, Color.White, 0.5 * math.sin(s * math.Pi))
      }
    }
  }

  private def shelf(amb: Double, u: Double, content: CardContent): Unit = {
    val w                                        = if (tall) W * 0.8 else W * 0.25
    val x                                        = if (tall) W * 0.1 else W * 0.735
    val y                                        = H * (if (tall) 0.93 else 0.8)
    val q                                        = u * (if (tall) 0.84 else 1.06)
    val dark                                     = hex("#7c4f28")
    def on(place: Double): Affine                = Affine.moved(x + w * place, y).scale(q, q)
    def put(place: Double)(thing: => Unit): Unit = saved {
      c.translate(x + w * place, y)
      c.scale(q, q)
      thing
    }
    sheet(Lay.flat("shelf", 1, Refresh.Still).within(x - 40.0 * q, y - 195.0 * q, x + w + 40.0 * q, y + 42.0 * q)) {
      round(x, y, w, 13.0 * q, 3, hex("#b07a44"))
      box(x, y + 9.0 * q, w, 5.0 * q, dark)
      fillNow(
        s"M${x + w * 0.14} ${y + 13.0 * q}h${9.0 * q}l${-9.0 * q} ${26.0 * q}zM${x + w * 0.86} ${y + 13.0 * q}h${-9.0 * q}l${9.0 * q} ${26.0 * q}z",
        dark,
      )
      put(0.2)(pineInPot())
      put(0.52)(cup())
      put(0.82) {
        c.translate(-33, -48)
        c.scale(1.42, 1.42)
        animal(content.year.animal)
      }
    }
    steam(on(0.52), amb)
  }

  /** The circle that a pen draws around the day. `k` is how much of it is there. */
  private def markDay(m: Affine, k: Double): Unit = shapes { shapes =>
    def place(i: Int): (Double, Double) = {
      val a = -1.9 + i / 70.0 * (Tau + 0.28)
      val q = 25.0 + math.sin(a * 2.0) * 0.9 + i / 70.0 * 0.9
      (math.cos(a) * q, 66.0 + math.sin(a) * q)
    }
    (0 until math.ceil(70.0 * k).toInt).foreach { i =>
      val (x0, y0) = place(i)
      val (x1, y1) = place(i + 1)
      val width    = (2.4 + math.sin(i * 0.16) * 0.7) * m.size
      shapes.line(m.x(x0, y0), m.y(x0, y0), m.x(x1, y1), m.y(x1, y1), width, round = true, hex("#ff7a2c"), 1)
    }
  }

  /** The page of 31 December: its corner lifts, then the page comes off. `off` goes from 0 to 1. */
  private def oldPage(t: Double, off: Double, content: CardContent, pose: Affine, in: Double): Unit = {
    val lift = ease(seg(t, CardTime.Calendar + 0.7, CardTime.Tear)) * (1.0 + 0.06 * math.sin(t * 9.0))
    val e    = off * off
    val f    = 6.0 + lift * 34.0
    val way  = pose
      .move(-50.0 + e * 70.0, 14.0 + e * 210.0 - math.sin(off * math.Pi) * 26.0)
      .turn(-0.5 * ease(off) - e * 0.5 + math.sin(off * 7.0) * 0.09)
      .scale(1, 1.0 - 0.22 * math.pow(math.sin(off * 6.0), 2.0))
      .move(50, -14)
    sheet(
      Lay
        .flat("oldPage", 0.5 + off, Refresh.Near(math.rint(f * 2.0) + (if (off > 0.0) 1000.0 else 0.0), 8.0))
        .placed(_ => way)
        .within(-52, 10, 52, 130)
        .fade(CalendarPage.stacked(in, 2.0))
    )(torn(f, off, content))
  }

  private def torn(f: Double, off: Double, content: CardContent): Unit = {
    saved {
      c.beginPath()
      c.moveTo(-50, 12)
      (0 to 25).foreach { i =>
        c.lineTo(-50.0 + i * 4.0, 12.0 + (if (off > 0.0) (if (i % 2 === 0) -0.6 else 1.6) else 0.0))
      }
      c.lineTo(50, 128.0 - f)
      c.lineTo(50.0 - f, 128)
      c.lineTo(-50, 128)
      c.closePath()
      ink(hex("#fff8e8"))
      c.fill()
      c.clip()
      page(CalendarDay.LastOfOldYear, content)
    }
    val g = c.createLinearGradient(50.0 - f, 128.0 - f, 50.0 - f * 0.4, 128.0 - f * 0.4)
    g.addColorStop(0, "#fffdf4")
    g.addColorStop(1, "#d8bf90")
    ink(g)
    c.beginPath()
    c.moveTo(50, 128.0 - f)
    c.quadraticCurveTo(50.0 - f * 0.7, 128.0 - f * 0.8, 50.0 - f * 0.96, 128.0 - f * 0.98)
    c.quadraticCurveTo(50.0 - f * 0.8, 128.0 - f * 0.6, 50.0 - f, 128)
    c.closePath()
    c.fill()
  }

  def draw(t: Double, amb: Double, content: CardContent): Unit = {
    val place = CalendarPlace.of(W, H)
    val u     = math.min(W, H) / 720.0
    val in    = out(seg(t, CardTime.Calendar - 0.3, CardTime.Calendar + 0.9))
    val off   = seg(t, CardTime.Tear, CardTime.Tear + CardTime.TearTime)
    val mark  = seg(t, CardTime.Mark, CardTime.Marked)
    val pose  =
      Affine.moved(place.x, place.y).scale(place.scale * lerp(1.12, 1.0, in), place.scale * lerp(1.12, 1.0, in))

    sheet(Lay.flat("wall", 0, Refresh.Still))(wall())
    leaves(amb, u)
    journey(amb)
    shelf(amb, u, content)
    sheet(
      Lay
        .flat("calendar", 1.2, Refresh.Still)
        .placed(_ => pose)
        .within(-51, 3, 51, 130)
        .fade(CalendarPage.stacked(in, 6.0))
    ) {
      box(-50, 4, 100, 125, hex("#e9d5ab"))
      List(4, 3, 2, 1).foreach { i =>
        box(-50.0 + i * 0.45, 12.0 + i * 0.9, 100.0 - i, 116.4, if (i % 2 === 0) hex("#f7ecd2") else hex("#e2d0aa"))
      }
      page(CalendarDay.FirstOfNewYear, content)
    }
    if (mark > 0.0 && t < CardTime.Dawn) markDay(pose, mark) else ()
    if (off < 1.0) oldPage(t, off, content, pose, in) else ()
    sheet(Lay.flat("top", 0.7, Refresh.Still).placed(_ => pose).within(-53, -7, 53, 15).fade(in)) {
      round(-52, 0, 104, 14, 1.4, hex("#c03a24"))
      box(-52, 11.4, 104, 2.6, hex("#8c2012"))
      List(-30, 30).foreach { x =>
        disc(x, 7, 2.6, hex("#5c140b"))
        line(s"M$x 7V-5", hex("#6e6257"), 2.4)
      }
      words(content, s"${content.year.old} - ${content.year.number}", 9.2, 7.4, hex("#ffe9c4"))
    }
  }
}

private[paint] object CalendarPage {

  /** The widest text on the page, which is 100 units wide. */
  private val TextWidth: Double = 88.0

  /** The opacity of `count` papers on each other when each one has the opacity `a`. */
  private def stacked(a: Double, count: Double): Double = 1.0 - math.pow(1.0 - a, count)
}
