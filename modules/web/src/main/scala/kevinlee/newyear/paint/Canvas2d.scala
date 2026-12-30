package kevinlee.newyear.paint

import kevinlee.newyear.card.Color
import kevinlee.newyear.model.TextDirection
import org.scalajs.dom

import scala.annotation.nowarn
import scala.scalajs.js

/** The parts of a 2D canvas that the drawing uses. The types of `scala-js-dom` do not have all of them. */
@js.native
private[paint] trait Canvas2d extends js.Object {
  val canvas: dom.HTMLCanvasElement = js.native

  // scalafix:off DisableSyntax.var
  var fillStyle: js.Any                = js.native
  var strokeStyle: js.Any              = js.native
  var lineWidth: Double                = js.native
  var lineCap: String                  = js.native
  var lineJoin: String                 = js.native
  var globalAlpha: Double              = js.native
  var globalCompositeOperation: String = js.native
  var shadowColor: String              = js.native
  var shadowBlur: Double               = js.native
  var shadowOffsetX: Double            = js.native
  var shadowOffsetY: Double            = js.native
  var font: String                     = js.native
  var textAlign: String                = js.native
  var direction: String                = js.native
  // scalafix:on DisableSyntax.var

  def save(): Unit                                                                                           = js.native
  def restore(): Unit                                                                                        = js.native
  def translate(x: Double, y: Double): Unit                                                                  = js.native
  def scale(x: Double, y: Double): Unit                                                                      = js.native
  def rotate(angle: Double): Unit                                                                            = js.native
  def transform(a: Double, b: Double, c: Double, d: Double, e: Double, f: Double): Unit                      = js.native
  def setTransform(a: Double, b: Double, c: Double, d: Double, e: Double, f: Double): Unit                   = js.native
  def getTransform(): Matrix                                                                                 = js.native
  def clearRect(x: Double, y: Double, w: Double, h: Double): Unit                                            = js.native
  def fillRect(x: Double, y: Double, w: Double, h: Double): Unit                                             = js.native
  def strokeRect(x: Double, y: Double, w: Double, h: Double): Unit                                           = js.native
  def beginPath(): Unit                                                                                      = js.native
  def closePath(): Unit                                                                                      = js.native
  def moveTo(x: Double, y: Double): Unit                                                                     = js.native
  def lineTo(x: Double, y: Double): Unit                                                                     = js.native
  def quadraticCurveTo(cx: Double, cy: Double, x: Double, y: Double): Unit                                   = js.native
  def bezierCurveTo(ax: Double, ay: Double, bx: Double, by: Double, x: Double, y: Double): Unit              = js.native
  def arc(x: Double, y: Double, r: Double, from: Double, to: Double): Unit                                   = js.native
  def arc(x: Double, y: Double, r: Double, from: Double, to: Double, back: Boolean): Unit                    = js.native
  def ellipse(x: Double, y: Double, rx: Double, ry: Double, a: Double, from: Double, to: Double): Unit       = js.native
  def ellipse(
    x: Double,
    y: Double,
    rx: Double,
    ry: Double,
    a: Double,
    from: Double,
    to: Double,
    back: Boolean,
  ): Unit                                                                                                    = js.native
  def rect(x: Double, y: Double, w: Double, h: Double): Unit                                                 = js.native
  def arcTo(ax: Double, ay: Double, bx: Double, by: Double, r: Double): Unit                                 = js.native
  def fill(): Unit                                                                                           = js.native
  def fill(path: Path): Unit                                                                                 = js.native
  def stroke(): Unit                                                                                         = js.native
  def stroke(path: Path): Unit                                                                               = js.native
  def clip(): Unit                                                                                           = js.native
  def clip(path: Path): Unit                                                                                 = js.native
  def clip(rule: String): Unit                                                                               = js.native
  def setLineDash(parts: js.Array[Double]): Unit                                                             = js.native
  def measureText(text: String): TextSize                                                                    = js.native
  def fillText(text: String, x: Double, y: Double): Unit                                                     = js.native
  def strokeText(text: String, x: Double, y: Double): Unit                                                   = js.native
  def drawImage(image: dom.HTMLCanvasElement, x: Double, y: Double, w: Double, h: Double): Unit              = js.native
  def drawImage(
    image: dom.HTMLCanvasElement,
    sx: Double,
    sy: Double,
    sw: Double,
    sh: Double,
    x: Double,
    y: Double,
    w: Double,
    h: Double,
  ): Unit                                                                                                    = js.native
  def createPattern(image: dom.HTMLCanvasElement, repetition: String): js.Any                                = js.native
  def createImageData(w: Double, h: Double): dom.ImageData                                                   = js.native
  def putImageData(data: dom.ImageData, x: Double, y: Double): Unit                                          = js.native
  def createLinearGradient(x0: Double, y0: Double, x1: Double, y1: Double): Gradient                         = js.native
  def createRadialGradient(x0: Double, y0: Double, r0: Double, x1: Double, y1: Double, r1: Double): Gradient = js.native
}

/** The size of a text in pixels. The types of `scala-js-dom` have only the width. */
@js.native
private[paint] trait TextSize extends js.Object {
  val width: Double                    = js.native
  val actualBoundingBoxAscent: Double  = js.native
  val actualBoundingBoxDescent: Double = js.native
}

@js.native
private[paint] trait Matrix extends js.Object {
  val a: Double = js.native
  val b: Double = js.native
  val c: Double = js.native
  val d: Double = js.native
  val e: Double = js.native
  val f: Double = js.native
}

@js.native
private[paint] trait Gradient extends js.Object {
  def addColorStop(at: Double, color: String): Unit = js.native
}

/** A path of a canvas, from the text of an SVG path. */
@js.native
@js.annotation.JSGlobal("Path2D")
@nowarn("msg=unused")
private[paint] class Path(d: String) extends js.Object {
  def this() = this("")
  def moveTo(x: Double, y: Double): Unit                                   = js.native
  def quadraticCurveTo(cx: Double, cy: Double, x: Double, y: Double): Unit = js.native
}

/** What fills a shape: a color, a color with an opacity, or a gradient. */
private[paint] type Ink = Color | String | Gradient

private[paint] object Canvas2d {

  /** A new canvas that is not on the page, with nothing to draw on it yet. */
  def bare(): dom.HTMLCanvasElement =
    dom.document.createElement("canvas").asInstanceOf[dom.HTMLCanvasElement] // scalafix:ok DisableSyntax.asInstanceOf

  /** A new canvas that is not on the page. */
  def make(): Canvas2d = of(bare())

  def of(canvas: dom.HTMLCanvasElement): Canvas2d =
    canvas.getContext("2d").asInstanceOf[Canvas2d] // scalafix:ok DisableSyntax.asInstanceOf

  extension (ink: Ink) {
    def js: scala.scalajs.js.Any = ink.asInstanceOf[scala.scalajs.js.Any] // scalafix:ok DisableSyntax.asInstanceOf
  }

  extension (c: Canvas2d) {
    def turn(direction: TextDirection): Unit = c.direction = direction.code

    /** Gives the memory of the pixels back at once. With no use of the canvas, the browser does this only at some later time. */
    def release(): Unit = {
      c.canvas.width = 0
      c.canvas.height = 0
    }

    /** Adds a box with round corners to the path. Safari has `roundRect` only since version 16, so this does not use it. */
    def roundBox(x: Double, y: Double, w: Double, h: Double, r: Double): Unit = {
      val corner = math.max(0.0, math.min(r, math.min(w, h) / 2.0))
      c.moveTo(x + corner, y)
      c.arcTo(x + w, y, x + w, y + h, corner)
      c.arcTo(x + w, y + h, x, y + h, corner)
      c.arcTo(x, y + h, x, y, corner)
      c.arcTo(x, y, x + w, y, corner)
      c.closePath()
    }
  }
}
