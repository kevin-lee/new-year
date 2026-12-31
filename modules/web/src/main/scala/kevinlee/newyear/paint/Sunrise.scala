package kevinlee.newyear.paint

import cats.syntax.all.*
import kevinlee.newyear.card.Color.{hex, mix, ramp}
import kevinlee.newyear.card.Ease.*
import kevinlee.newyear.card.{CardTime, Color}
import kevinlee.newyear.message.{LineRole, MessageFont, MessageLayout, PlacedLetter, TextBox}
import kevinlee.newyear.model.NewYearCard
import kevinlee.newyear.paint.Canvas2d.*
import kevinlee.newyear.sheet.*

/** The place and the radius of the sun. `up` is how far it is on its way up. */
final private[paint] case class SunPlace(x: Double, y: Double, radius: Double, up: Double)

/** The first sunrise of the year. The letters of the message come out of the sea. The sun has only a soft glow and no rays,
  * because rays can look like the Rising Sun flag.
  */
final private[paint] class Sunrise(pen: Pen, light: Light) {

  import pen.{light as _, *}

  def horizon: Double = H * (if (tall) 0.75 else 0.77)

  /** The sun starts as the circle on the calendar, sinks into the sea, and then rises. */
  def sunAt(t: Double): SunPlace = {
    val from   = CalendarPlace.of(W, H)
    val radius = math.min(W, H) * (if (tall) 0.14 else 0.105)
    // It starts at once, because `inOut` would wait first.
    val go     = ease(seg(t, CardTime.Dawn, CardTime.Sink))
    val up     = ease(seg(t, CardTime.RiseStart, CardTime.RiseEnd))
    val low    = horizon + radius * 2.1
    SunPlace(
      lerp(from.x, W / 2.0, go),
      lerp(lerp(from.middle, low, go), H * (if (tall) 0.125 else 0.135), up),
      lerp(from.radius, radius * 1.3, go) * lerp(1.0, 0.72, up),
      up,
    )
  }

  private def sunlight(t: Double, amb: Double, sun: SunPlace, day: Double, low: Double, seen: Double): Unit = {
    val yh    = horizon
    val big   = math.max(W, H)
    val r     = sun.radius
    val first = seg(t, CardTime.Dawn + CardTime.RoomFade, CardTime.RiseStart + 0.7)
    val flick = 1.0 + 0.02 * math.sin(amb * 1.7)
    // First only the sky above the sea glows, then the sun itself comes up.
    pen.light { shapes =>
      shapes.soft(sun.x, yh, big * 0.72, H * 0.42, hex("#f8743c"), 0.55 * first * (1.0 - day * 0.85), 2)
      shapes.soft(sun.x, yh, big * 0.36, H * 0.15, hex("#ffbd78"), 0.72 * first * (1.0 - day * 0.8), 2)
      shapes.soft(
        sun.x,
        sun.y,
        big * lerp(0.46, 0.6, day),
        big * lerp(0.36, 0.42, day),
        mix(hex("#fff0d8"), hex("#ff8c44"), low),
        lerp(0.62, 0.36, low) * seen,
        2.2,
      )
      shapes.soft(
        sun.x,
        sun.y,
        r * lerp(5.0, 4.4, low) * flick,
        r * lerp(5.0, 4.0, low) * flick,
        mix(hex("#ffefc4"), hex("#ff9a42"), low),
        lerp(0.62, 0.4, low) * seen,
        2,
      )
      shapes.soft(
        sun.x,
        sun.y,
        r * 2.1 * flick,
        r * 2.05 * flick,
        mix(hex("#fff0bc"), hex("#ffa84c"), low),
        lerp(0.5, 0.42, low) * seen,
        1.6,
      )
    }
    // The size of the sun changes a lot on its way, so its sheet is in the pixels of the page.
    lightSheet(
      Lay
        .flat("sun", 0, Refresh.When(math.rint(sun.y * D) + math.rint(low * 200.0) * 10000.0))
        .placed(_.move(sun.x, sun.y))
        .within(-r * 1.5, -r * 1.5, r * 1.5, r * 1.5)
    ) {
      light.sun(0, 0, r, low)
      // Near the sea, the air makes the lower part of the sun red.
      if (low > 0.02) saved {
        c.globalCompositeOperation = "source-atop"
        c.beginPath()
        c.arc(0, 0, r * 1.1, 0, Tau)
        c.clip()
        val g = c.createLinearGradient(0, yh - sun.y - r * 1.5, 0, yh - sun.y)
        g.addColorStop(0, "rgba(255,104,34,0)")
        g.addColorStop(1, "rgba(255,122,48,.42)")
        ink(g)
        c.fillRect(-r * 1.2, -r * 1.2, r * 2.4, r * 2.4)
      }
      else ()
    }
  }

  /** A state for the colors of the morning, in steps that are too small to see. */
  private def step(day: Double): Double = math.rint(day * 40.0)

  private def clouds(amb: Double, sun: SunPlace, day: Double, seen: Double): Unit = {
    val yh    = horizon
    val big   = math.max(W, H)
    val r     = Dice(17)
    val count = if (tall) 9 else 13
    List(0, 1).foreach { pass =>
      (pass until count by 2).foreach { i =>
        val q    = r.roll()
        val x    = (r.roll() * 1.5 * W + amb * (2.0 + q * 5.0)) % (W * 1.5) - W * 0.25
        val y    = yh * (0.1 + q * 0.78)
        val w    = W * (0.16 + (1.0 - q) * 0.2) * (if (tall) 1.6 else 1.0)
        val h    = H * (0.05 - q * 0.028)
        val near = 1.0 - unit(math.hypot(x - sun.x, (y - sun.y) * 1.5) / (big * 0.42))
        val warm = near * seen
        val body = ramp(
          Vector(
            mix(hex("#2c2660"), hex("#3a2a62"), q),
            mix(hex("#7c5288"), hex("#a65a78"), q),
            mix(hex("#d99aa0"), hex("#f3a07c"), q),
            mix(hex("#eadfe6"), hex("#fbd9b8"), q),
          ),
          day,
        )
        val edge = ramp(
          Vector(
            mix(hex("#4a3a7c"), hex("#7c4676"), q),
            mix(hex("#c8788c"), hex("#ff9a6a"), q),
            mix(hex("#ffd0b0"), hex("#ffce8c"), q),
            mix(Color.White, hex("#fff2d0"), q),
          ),
          day,
        )
        sheet(
          Lay
            .flat(s"cloud$i", 0.7, Refresh.Near(step(day) + math.rint(warm * 15.0), 18.0))
            .placed(_.move(x, y))
            .within(-w * 0.75, -h * 1.6, w * 0.8, h)
            .fade(0.9)
        )(cloud(0, 0, w, h, mix(body, hex("#ffb27a"), warm * 0.4), mix(edge, hex("#fff0c8"), warm * 0.8), i + 100))
      }
    }
  }

  /** Mountains at both sides. `gap` is half of the open sea, and `heights` gives the shape. */
  private def mountains(color: Color, middle: Double, gap: Double, size: Double)(heights: Int => Double): Unit = {
    val yh = horizon
    ink(color)
    c.beginPath()
    c.moveTo(-9, yh + 4.0)
    (0 to 80).foreach { i =>
      val u = i / 80.0
      val e = math.max(0.0, math.abs(u - middle) - gap)
      c.lineTo(u * W, yh - e * H * size * heights(i))
    }
    c.lineTo(W + 9.0, yh + 4.0)
    c.fill()
  }

  private def measured(family: String)(text: String, size: Double): TextBox = {
    c.font = s"400 ${size}px $family"
    val found = c.measureText(text)
    TextBox(found.width, found.actualBoundingBoxAscent, found.actualBoundingBoxDescent)
  }

  /** The fonts of a message. The names can have letters of any script. */
  private def familyOf(card: NewYearCard): String =
    MessageFont.of(card.language, card.from :: card.to.toList.map(_.name)).stack

  /** The layout of the last message, with its fonts and the size of the picture. It takes too long for each frame. */
  private var known: Option[(NewYearCard, Double, Double, String, MessageLayout)] =
    none // scalafix:ok DisableSyntax.var

  /** The next frame makes a new layout, because a font can be there now. */
  def forget(): Unit = known = none

  private def layoutOf(card: NewYearCard): (String, MessageLayout) = known match {
    case Some((before, width, height, family, layout)) if (before eq card) && width === W && height === H =>
      (family, layout)
    case Some(_) | None =>
      val family = familyOf(card)
      val layout = MessageLayout.of(card, W, H)(measured(family))
      known = (card, W, H, family, layout).some
      (family, layout)
  }

  /** The 3 looks of a letter. When it comes out of the sea, it is orange, and then it gets its own color. */
  private enum Look {
    case Edge
    case Wet
    case Dry
  }

  private def letter(family: String, q: PlacedLetter, look: Look): Unit = {
    val large = q.role === LineRole.NewYear
    c.textAlign = "center"
    c.lineJoin = "round"
    c.font = s"400 ${q.size}px $family"
    c.turn(q.direction)
    look match {
      case Look.Edge =>
        c.strokeStyle = "#fff4d4"
        // Half of the line is on each side of the outline of the letter.
        c.lineWidth = q.size * q.role.edge * 2.0
        c.strokeText(q.text, 0, 0)
      case Look.Wet =>
        ink(hex("#ff9a3c"))
        c.fillText(q.text, 0, 0)
      case Look.Dry =>
        ink(if (large) hex("#a82412") else hex("#471322"))
        c.fillText(q.text, 0, 0)
    }
  }

  private def letters(t: Double, amb: Double, card: NewYearCard): Unit = {
    val yh               = horizon
    val (family, layout) = layoutOf(card)
    val count            = layout.letters.length
    val top              = yh - H * (if (tall) 0.045 else 0.02) - layout.height
    val wet              = seg(t, CardTime.Words + 0.5, CardTime.Words + 2.0)
    // All the light edges are below all the letters. While the letters change their color, the new color covers the old one.
    above(yh + H * 0.012)(
      List((Look.Edge, 0.42, 1.0), (Look.Wet, 0.0, if (wet < 1.0) 1.0 else 0.0), (Look.Dry, 0.0, wet)).foreach {
        case (look, shadow, a) =>
          layout.letters.foreach { q =>
            val e = CardTime.letterRise(t, q.index, count)
            // The same letter in the same size is the same picture.
            if (preparing || (e > 0.0 && a > 0.0)) {
              val x    = W / 2.0 + q.x
              val y    = lerp(yh + q.size * 1.1, top + q.y, e) + math.sin(amb * 1.4 + q.index * 0.5) * H * 0.002
              val half = q.size * (0.75 + q.text.length * 0.5)
              sheet(
                Lay
                  .flat(s"$look ${q.text} ${q.size} ${q.role} ${q.direction}", shadow, Refresh.Still)
                  .placed(_.move(x, y).turn((1.0 - e) * math.sin(q.index * 2.3) * 0.7))
                  .within(-half, -q.size * 1.4, half, q.size * 0.7)
                  .fade(a)
              )(letter(family, q, look))
            } else ()
          }
      }
    )
  }

  private val Sea: Vector[Vector[Color]] = Vector(
    Vector(hex("#2d2458"), hex("#a85c68"), hex("#ee9470"), hex("#f3bb90")),
    Vector(hex("#262052"), hex("#84487a"), hex("#cc7c86"), hex("#e2a392")),
    Vector(hex("#1f1c4c"), hex("#643c76"), hex("#a06c98"), hex("#b68aa6")),
    Vector(hex("#191843"), hex("#46306a"), hex("#70609a"), hex("#8683b8")),
    Vector(hex("#131338"), hex("#31275c"), hex("#485292"), hex("#5876b2")),
    Vector(hex("#0d0e2c"), hex("#22204e"), hex("#324480"), hex("#3a5e9c")),
  )

  private val FoamColors: Vector[Color] = Vector(hex("#6a5a9c"), hex("#ffb48c"), hex("#ffe0b0"), hex("#fff4d8"))

  private def sea(amb: Double, sun: SunPlace, day: Double, low: Double, shining: Double): Unit = {
    val yh                      = horizon
    def half(q: Double): Double = sun.radius * (0.5 + q * lerp(1.7, 5.4, 1.0 - low))
    def edge(k: Int): Double    = yh + math.pow(k / 6.0, 1.3) * (H - yh)
    Sea.zipWithIndex.foreach {
      case (colors, i) =>
        val y0     = edge(i)
        val y1     = edge(i + 1)
        val swell  = (0.0022 + i * 0.0022) * H
        val length = (60.0 + i * 34.0) * math.max(0.7, W / 1300.0)
        val turn   = if (i % 2 === 0) -1.0 else 1.0
        val wave   = Wave(
          y0,
          swell,
          length,
          amb * (0.6 + i * 0.14) * turn + i * 1.7,
          0.5 * swell,
          length * 2.3,
          amb * 0.5 + i,
        )
        val foam   = ramp(colors.zip(FoamColors).map { case (color, foam) => mix(color, foam, 0.45) }, day)
        water(wave, 0.8, ramp(colors, day), Foam(foam, 1.0 + i * 0.3, 1.0 + i * 0.4).some)
        // The next sheet of water hides the light below its own edge.
        lightBelow(wave.lower(1)) { shapes =>
          val middle = (y0 + y1) / 2.0
          shapes.soft(
            sun.x,
            middle,
            half((middle - yh) / (H - yh)) * 1.9,
            (y1 - y0) * 1.1,
            mix(hex("#ffcf8a"), hex("#f77f3a"), low),
            0.34 * shining,
            1.6,
          )
          light.path(
            shapes,
            sun.x,
            yh,
            y0 + swell * 0.6,
            y1 + swell,
            H,
            half,
            amb,
            shining,
            mix(hex("#ffd07c"), hex("#f98238"), low),
            mix(hex("#fff6d6"), hex("#ffcf86"), low),
            i,
          )
        }
    }
  }

  private def boat(day: Double): Unit = {
    fill("M-26 0H28L18 11H-19Z", ramp(Vector(hex("#0d0d2c"), hex("#2c1a40"), hex("#5a2c3c"), hex("#8a3a2c")), day))
    fill("M0 -3V-58Q24 -30 22 -3Z", ramp(Vector(hex("#4a3f78"), hex("#c88a94"), hex("#ffdcb4"), hex("#fff6e2")), day))
    fill(
      "M-3 -3V-46Q-18 -22 -20 -3Z",
      ramp(Vector(hex("#3c3368"), hex("#a8707c"), hex("#f0bc98"), hex("#f3dcc0")), day),
    )
  }

  def draw(t: Double, amb: Double, content: CardContent): Unit = {
    val yh    = horizon
    val sun   = sunAt(t)
    val day   = ease(seg(t, CardTime.RiseStart + 0.3, CardTime.RiseEnd))
    val low   = 1.0 - ease(seg((yh - sun.y) / H, 0.02, 0.4))
    val seen  = ease(seg((yh - sun.y) / sun.radius, -1.25, 0.7))
    val first = seg(t, CardTime.Dawn + CardTime.RoomFade, CardTime.RiseStart + 0.7)

    sky(
      yh,
      ramp(Vector(hex("#0c1138"), hex("#27346f"), hex("#3f62a6"), hex("#4f8cc6")), day),
      ramp(Vector(hex("#1d1c4e"), hex("#54407e"), hex("#9c7fae"), hex("#b4bfd2")), day),
      ramp(Vector(hex("#35245a"), hex("#9c4a6c"), hex("#e58a6c"), hex("#fbc698")), day),
      ramp(Vector(hex("#43285c"), hex("#cc5f50"), hex("#f8994f"), hex("#ffb469")), day),
    )
    stars(130, 51, amb, yh * 0.7, 1.0 - seg(t, CardTime.RiseStart, CardTime.RiseStart + 1.8))
    sunlight(t, amb, sun, day, low, seen)
    veil = 0.74
    clouds(amb, sun, day, seen)
    veil = 1.0
    sheet(Lay.flat("farMountains", 0.6, Refresh.Near(step(day), 14.0)).within(-9, yh - H * 0.17, W + 9.0, yh + 5.0))(
      mountains(
        ramp(Vector(hex("#1d1a48"), hex("#5c3a6c"), hex("#b0707c"), hex("#a88aa0")), day),
        0.5,
        0.2,
        0.3,
      )(i => 1.0 + 0.5 * math.sin(i * 0.62) + 0.22 * math.sin(i * 1.9))
    )
    sheet(Lay.flat("mountains", 0.7, Refresh.Near(step(day), 14.0)).within(-9, yh - H * 0.17, W + 9.0, yh + 5.0))(
      mountains(
        ramp(Vector(hex("#15143c"), hex("#43285a"), hex("#8a4e68"), hex("#7c6488")), day),
        0.47,
        0.32,
        0.42,
      )(i => 1.0 + 0.45 * math.sin(i * 0.5 + 2.0) + 0.2 * math.sin(i * 1.5))
    )
    if (t > CardTime.Words || preparing) content.card.foreach(letters(t, amb, _)) else ()
    sea(amb, sun, day, low, math.max(0.16 * first, seen))
    val large = H / 720.0 * (if (tall) 0.8 else 1.1)
    sheet(
      Lay
        .flat("boat", 0.8, Refresh.Near(step(day), 14.0))
        .placed(
          _.move(W * 0.2 + amb * 0.8 % 60.0, yh + (H - yh) * 0.16 + math.sin(amb * 0.9) * 1.4)
            .turn(math.sin(amb * 0.7) * 0.03)
            .scale(large, large)
        )
        .within(-27, -59, 29, 12)
    )(boat(day))
    val gulls = seg(t, CardTime.RiseStart + 2.0, CardTime.RiseStart + 3.4)
    if (gulls > 0.0)
      (0 until 6).foreach { i =>
        Birds.bird(
          pen,
          s"gull$i ",
          W * (0.06 + i * 0.05) + math.sin(amb * 0.4 + i) * 9.0 + (t - CardTime.RiseStart - 2.0) * W * 0.002,
          H * (0.1 + (i * 2 % 5) * 0.03),
          clamp(H / 760.0, 0.7, 1.5) * (1.0 - i * 0.06),
          amb * 5.0 + i * 1.7,
          hex("#4b2c48"),
          0.6,
          gulls,
        )
      }
    else ()
  }
}
