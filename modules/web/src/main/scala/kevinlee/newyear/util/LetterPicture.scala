package kevinlee.newyear.util

import cats.effect.IO
import cats.syntax.all.*
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.paint.LetterPainter
import kevinlee.newyear.view.Ids
import org.scalajs.dom

import scala.util.Try

/** The picture on the letter. It draws the picture again when its window gets another size, for example when the visitor turns
  * the phone or when a font of the words arrives.
  *
  * The letter shows after a drawing failed, so this drawing can fail too. The window then goes away, and the words stay.
  */
object LetterPicture {

  /** Watches the size of the window. There is only 1 letter. */
  private var watcher: Option[dom.ResizeObserver] = none // scalafix:ok DisableSyntax.var

  def show(year: CardYear): IO[Unit] =
    Browser
      .awaitElement(Ids.LetterPicture)
      .flatMap {
        case canvas: dom.HTMLCanvasElement => IO(watch(canvas, year))
        case _ => IO.unit
      }
      .handleError(_ => ())

  private def watch(canvas: dom.HTMLCanvasElement, year: CardYear): Unit = {
    watcher.foreach(_.disconnect())
    canvas.parentElement.removeAttribute("hidden")
    orHide(canvas) {
      val made = new dom.ResizeObserver((_, _) => orHide(canvas)(draw(canvas, year)))
      watcher = made.some
      // The browser also calls the observer for the first size.
      made.observe(canvas)
    }
  }

  private def draw(canvas: dom.HTMLCanvasElement, year: CardYear): Unit = {
    val (width, height) = (canvas.clientWidth.toDouble, canvas.clientHeight.toDouble)
    if (width > 0.0 && height > 0.0)
      LetterPainter.draw(canvas, width, height, math.min(3.0, dom.window.devicePixelRatio), year)
    else ()
  }

  private def orHide(canvas: dom.HTMLCanvasElement)(run: => Unit): Unit =
    Try(run).fold(
      { error =>
        error.printStackTrace()
        canvas.parentElement.setAttribute("hidden", "")
      },
      identity,
    )
}
