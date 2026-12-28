package kevinlee.newyear.paint

import kevinlee.newyear.card.Color.hex
import kevinlee.newyear.card.Ease.*
import kevinlee.newyear.card.{CardYear, Color}
import kevinlee.newyear.paint.Canvas2d.*
import org.scalajs.dom

/** The picture on the letter: the animal of the year at the first sunrise, in the same paper cut style as the card.
  *
  * A browser that cannot draw the card shows it, so it uses only a 2D canvas and no WebGL. It does not move.
  */
object LetterPainter {

  /** `width` and `height` are the size of the window on the page, and `density` is the number of pixels for each of its units. */
  def draw(canvas: dom.HTMLCanvasElement, width: Double, height: Double, density: Double, year: CardYear): Unit = {
    canvas.width = math.round(width * density).toInt
    canvas.height = math.round(height * density).toInt
    val c = Canvas2d.of(canvas)
    c.setTransform(density, 0, 0, density, 0, 0)
    new LetterScene(c, width, height, density).draw(year)
  }
}

/** The colors of a sheep. */
final private[paint] case class SheepColors(
  wool: Color,
  curl: Color,
  tail: Color,
  face: Color,
  leg: Color,
  farLeg: Color,
  horn: Color,
  hornLine: Color,
  scarf: Color,
  ink: Color,
  cheek: Color,
)

private[paint] object SheepColors {
  val Red: SheepColors = SheepColors(
    wool = hex("#c43522"),
    curl = hex("#e8674a"),
    tail = hex("#8f1f18"),
    face = hex("#f7dfc2"),
    leg = hex("#4b1a1c"),
    farLeg = hex("#2f1013"),
    horn = hex("#e3ad4b"),
    hornLine = hex("#a9701f"),
    scarf = hex("#f3c65c"),
    ink = hex("#3a1518"),
    cheek = hex("#e2543c"),
  )
}

/** Draws in the units of the page. The picture is imperative code on a canvas, as in [[Pen]], but it has no sheets that move. */
final private[paint] class LetterScene(c: Canvas2d, width: Double, height: Double, density: Double) {

  /** The size of the things in the picture. They are made for a window of 300 x 250. */
  private val size: Double = math.min(width / 300.0, height / 250.0)

  private val snow: Color = hex("#f5e8d6")

  def draw(year: CardYear): Unit = {
    sky()
    sheet(hex("#9b5470"), 5)(hill(height * 0.66, 9, 60.0 * size, 2))
    sheet(hex("#7d3f5f"), 5)(hill(height * 0.76, 8, 80.0 * size, 4))
    pine(width * 0.1, height * 0.85, 1.05 * size)
    pine(width * 0.92, height * 0.86, 1.35 * size)
    sheet(snow, 6)(hill(height * 0.86, 5, 110.0 * size, 1))
    animal(year)
    plum(width + 4.0, 26.0 * size, 0.95 * size)
    grain()
  }

  /** The animal and the color of the year. */
  private def animal(year: CardYear): Unit = year match {
    case CardYear.Year2027 => at(width * 0.55, height * 0.945, 1.3 * size)(sheep(SheepColors.Red))
  }

  // --- the tools -------------------------------------------------------------------------------------------

  private def saved(f: => Unit): Unit = {
    c.save()
    f
    c.restore()
  }

  private def at(x: Double, y: Double, scale: Double)(f: => Unit): Unit = saved {
    c.translate(x, y)
    c.scale(scale, scale)
    f
  }

  private def shadow(lift: Double): Unit = {
    // A canvas does not scale a shadow, so its size is in pixels.
    c.shadowColor = "rgba(20,8,20,0.45)"
    c.shadowBlur = lift * 2.0 * density
    c.shadowOffsetX = lift * 0.4 * density
    c.shadowOffsetY = lift * 0.7 * density
  }

  /** A sheet of paper with the shape `path`, `lift` above the paper below it. */
  private def sheet(ink: Ink, lift: Double)(path: => Unit): Unit = saved {
    shadow(lift)
    c.beginPath()
    path
    c.fillStyle = ink.js
    c.fill()
  }

  private def dot(x: Double, y: Double, r: Double): Unit = {
    c.moveTo(x + r, y)
    c.arc(x, y, r, 0, Tau)
  }

  private def disc(x: Double, y: Double, r: Double, ink: Ink): Unit = {
    c.beginPath()
    c.arc(x, y, r, 0, Tau)
    c.fillStyle = ink.js
    c.fill()
  }

  private def stroke(ink: Ink, w: Double)(path: => Unit): Unit = {
    c.beginPath()
    path
    c.strokeStyle = ink.js
    c.lineWidth = w
    c.lineCap = "round"
    c.stroke()
  }

  // --- the place --------------------------------------------------------------------------------------------

  /** The sun is only a soft glow. It has no rays and no edge. */
  private def sky(): Unit = {
    val colors = c.createLinearGradient(0, 0, 0, height * 0.8)
    List(hex("#2a2350"), hex("#7a3f68"), hex("#e0805f"), hex("#ffc983")).zipWithIndex.foreach {
      case (color, i) => colors.addColorStop(i / 3.0, color.css)
    }
    c.fillStyle = colors
    c.fillRect(0, 0, width, height)

    val dice = new Dice(9)
    (0 until 34).foreach { _ =>
      val (x, y) = (dice.roll() * width, dice.roll() * height * 0.36)
      disc(x, y, 0.6 + dice.roll() * 1.1, hex("#ffecc8").alpha(0.3 + dice.roll() * 0.6))
    }

    val (x, y) = (width * 0.2, height * 0.47)
    val glow   = c.createRadialGradient(x, y, 0, x, y, 170.0 * size)
    glow.addColorStop(0, hex("#fffae1").css)
    glow.addColorStop(0.12, hex("#fff0c4").alpha(0.95))
    glow.addColorStop(0.3, hex("#ffd68c").alpha(0.5))
    glow.addColorStop(1, hex("#ffbe78").alpha(0))
    c.fillStyle = glow
    c.fillRect(0, 0, width, height)
  }

  private def hill(y: Double, rise: Double, length: Double, phase: Double): Unit = {
    c.moveTo(-9, height + 9.0)
    (-1 to (width / 6.0).toInt + 2).map(_ * 6.0).foreach { x =>
      c.lineTo(
        x,
        y + rise * math.sin(x / length + phase) + rise * 0.35 * math.sin(x / length * 2.3 + phase * 2.0),
      )
    }
    c.lineTo(width + 18.0, height + 9.0)
    c.closePath()
  }

  private def pine(x: Double, y: Double, scale: Double): Unit = at(x, y, scale) {
    sheet(hex("#4a2a26"), 1)(c.rect(-2.5, -10, 5, 12))
    (0 until 3).foreach { i =>
      val (w, base) = (21.0 - i * 5.0, -8.0 - i * 14.0)
      sheet(hex("#3f3a58"), 2.5) {
        c.moveTo(0, base - 24.0)
        c.lineTo(w, base)
        c.quadraticCurveTo(0, base + 5.0, -w, base)
      }
      c.beginPath()
      c.moveTo(0, base - 24.0)
      c.lineTo(w * 0.42, base - 13.0)
      c.quadraticCurveTo(w * 0.1, base - 16.0, 0, base - 12.0)
      c.quadraticCurveTo(-w * 0.2, base - 16.0, -w * 0.42, base - 13.0)
      c.fillStyle = snow.css
      c.fill()
    }
  }

  /** A branch of a plum tree, which flowers in the cold. It comes from the right. */
  private def plum(x: Double, y: Double, scale: Double): Unit = at(x, y, scale) {
    c.scale(-1, 1)
    c.lineCap = "round"
    saved {
      shadow(3)
      c.strokeStyle = hex("#4b2a26").css
      List(
        7.0 -> "M0 0C40 14 70 6 112 34",
        4.5 -> "M52 10C74 -8 96 -8 118 -16",
        4.0 -> "M84 18C96 40 104 48 122 62",
        3.0 -> "M112 34C126 38 136 36 148 42",
      ).foreach {
        case (w, path) =>
          c.lineWidth = w
          c.stroke(new Path(path))
      }
    }
    val dice = new Dice(3)
    List[(Double, Double, Double)](
      (34, 8, 9),
      (66, -2, 10),
      (96, -10, 11),
      (120, -17, 8),
      (92, 26, 10),
      (116, 36, 11),
      (148, 42, 8),
      (106, 48, 9),
      (123, 63, 7),
      (62, 16, 7),
    ).foreach { case (bx, by, r) => blossom(bx, by, r, dice.roll() * Tau) }
  }

  private def blossom(x: Double, y: Double, r: Double, turn: Double): Unit = {
    val angles = (0 until 5).map(i => turn + i / 5.0 * Tau)
    sheet(hex("#f6b7a8"), 2)(
      angles.foreach(a => dot(x + math.cos(a) * r * 0.62, y + math.sin(a) * r * 0.62, r * 0.5))
    )
    disc(x, y, r * 0.24, hex("#c43522"))
    angles
      .map(_ + 0.6)
      .foreach(a => disc(x + math.cos(a) * r * 0.42, y + math.sin(a) * r * 0.42, r * 0.08, hex("#f3c65c")))
  }

  // --- the sheep --------------------------------------------------------------------------------------------

  /** A curl of the wool. */
  private def curl(x: Double, y: Double, r: Double, color: Color, w: Double): Unit = stroke(color, w)(
    (0 to 20).map(_ / 20.0).foreach { k =>
      val (a, q) = (k * 4.6 - 2.6, r * (1.0 - k * 0.62))
      c.lineTo(x + math.cos(a) * q, y + math.sin(a) * q)
    }
  )

  /** About 130 units wide. It stands on the line 0 and looks to the right. */
  private def sheep(colors: SheepColors): Unit = {
    List(-22.0 -> colors.farLeg, 22.0 -> colors.farLeg, -32.0 -> colors.leg, 12.0 -> colors.leg).foreach {
      case (x, color) =>
        sheet(color, 2) {
          c.moveTo(x - 4.0, -34)
          c.lineTo(x + 4.5, -34)
          c.lineTo(x + 3.4, 0)
          c.lineTo(x - 3.4, 0)
        }
    }
    sheet(colors.tail, 3) {
      dot(-55, -58, 9)
      dot(-59, -52, 6)
    }
    sheet(colors.wool, 6) {
      (0 until 15).map(_ / 15.0 * Tau).foreach(a => dot(-6.0 + math.cos(a) * 38.0, -56.0 + math.sin(a) * 23.0, 13.5))
      c.moveTo(36, -56)
      c.ellipse(-6, -56, 42, 27, 0, 0, Tau)
    }
    List[(Double, Double, Double)](
      (-34, -64, 8),
      (-14, -72, 8.5),
      (8, -66, 8),
      (-24, -46, 8.5),
      (-2, -50, 8),
      (18, -48, 7),
      (-42, -50, 6),
    ).foreach { case (x, y, r) => curl(x, y, r, colors.curl, 2.6) }
    sheet(colors.scarf, 3) {
      c.moveTo(26, -72)
      c.quadraticCurveTo(38, -56, 54, -56)
      c.lineTo(52, -47)
      c.quadraticCurveTo(32, -46, 20, -64)
    }
    head(colors)
  }

  private def head(colors: SheepColors): Unit = {
    // the ear and the face
    sheet(colors.face, 2) {
      c.moveTo(38, -88)
      c.quadraticCurveTo(22, -90, 20, -80)
      c.quadraticCurveTo(30, -74, 40, -80)
    }
    sheet(colors.face, 4) {
      c.moveTo(38, -94)
      c.quadraticCurveTo(56, -100, 66, -84)
      c.quadraticCurveTo(78, -72, 72, -64)
      c.quadraticCurveTo(64, -56, 52, -62)
      c.quadraticCurveTo(38, -70, 38, -94)
    }
    sheet(colors.wool, 3) {
      dot(38, -96, 9)
      dot(48, -101, 9.5)
      dot(58, -97, 7.5)
      dot(34, -88, 7)
    }
    curl(47, -100, 5.5, colors.curl, 2.2)
    horn(colors)
    // the eye, the mouth, the nose and the cheek
    stroke(colors.ink, 2)(c.arc(58, -81, 3.6, math.Pi * 1.1, math.Pi * 1.95))
    stroke(colors.ink, 2)(c.arc(66, -66, 3.4, 0.5, 2.2))
    c.beginPath()
    c.ellipse(71.4, -72, 2, 1.5, 0.6, 0, Tau)
    c.fillStyle = colors.ink.css
    c.fill()
    disc(57, -71, 4, colors.cheek.alpha(0.4))
  }

  private def horn(colors: SheepColors): Unit = {
    def angle(i: Int): Double                    = -1.9 - i * 0.02 * 6.6
    def middle(i: Int): (Double, Double, Double) = {
      val (a, q) = (angle(i), 15.0 * (1.0 - i * 0.02 * 0.74))
      (33.0 + math.cos(a) * q, -83.0 + math.sin(a) * q, 5.6 * (1.0 - i * 0.02 * 0.72))
    }
    sheet(colors.horn, 3)((0 to 50).map(middle).foreach { case (x, y, r) => dot(x, y, r) })
    (4 to 40 by 4).foreach { i =>
      val (x, y, r) = middle(i)
      val (dx, dy)  = (math.cos(angle(i)) * r * 0.8, math.sin(angle(i)) * r * 0.8)
      stroke(colors.hornLine, 1.1) {
        c.moveTo(x - dx, y - dy)
        c.lineTo(x + dx, y + dy)
      }
    }
  }

  // --- the paper --------------------------------------------------------------------------------------------

  /** The grain of the paper, over the whole picture. */
  private def grain(): Unit = {
    val side  = 256
    val noise = Canvas2d.make()
    noise.canvas.width = side
    noise.canvas.height = side
    val data  = noise.createImageData(side.toDouble, side.toDouble)
    val dice  = new Dice(2)
    (0 until side * side).foreach { i =>
      val grey = (128.0 + (dice.roll() - 0.5) * 74.0).toInt
      (0 until 3).foreach(channel => data.data(i * 4 + channel) = grey)
      data.data(i * 4 + 3) = 70
    }
    noise.putImageData(data, 0, 0)
    saved {
      c.globalCompositeOperation = "overlay"
      c.fillStyle = c.createPattern(noise.canvas, "repeat")
      c.fillRect(0, 0, width, height)
    }
  }
}
