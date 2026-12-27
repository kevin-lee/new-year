package kevinlee.newyear.paint

import kevinlee.newyear.card.Ease.*

/** The Korean flag, 3:2, in its official proportions. */
private[paint] object KoreanFlag {

  def picture(width: Double): Canvas2d = {
    val c = Canvas2d.make()
    c.canvas.width = width.toInt
    c.canvas.height = (width * 2.0 / 3.0).toInt
    c.scale(width / 72.0, width / 72.0)
    c.translate(36, 24)
    c.fillStyle = "#ffffff"
    c.fillRect(-36, -24, 72, 48)
    c.save()
    c.rotate(math.atan2(2, 3))
    c.fillStyle = "#0047a0"
    c.beginPath()
    c.arc(0, 0, 12, 0, Tau)
    c.fill()
    c.fillStyle = "#cd2e3a"
    c.fill(new Path("M-12 0A12 12 0 0 1 12 0A6 6 0 0 0 0 0A6 6 0 0 1-12 0Z"))
    c.restore()
    c.fillStyle = "#111111"
    // The 4 trigrams. A 1 is a whole bar, and a 0 is a bar in 2 parts.
    List[(Double, Double, String)]((-3, -2, "111"), (3, 2, "000"), (3, -2, "010"), (-3, 2, "101")).foreach {
      case (x, y, bars) =>
        c.save()
        c.rotate(math.atan2(x, -y))
        bars.zipWithIndex.foreach {
          case (bar, i) =>
            val d = -26.0 + i * 3.0
            if (bar.isDigit && bar.asDigit > 0) c.fillRect(-6, d, 12, 2)
            else {
              c.fillRect(-6, d, 5.5, 2)
              c.fillRect(0.5, d, 5.5, 2)
            }
        }
        c.restore()
    }
    c
  }
}
