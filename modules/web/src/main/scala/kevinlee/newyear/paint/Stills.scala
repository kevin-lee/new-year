package kevinlee.newyear.paint

import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.{Language, Languages}
import kevinlee.newyear.model.{NewYearCard, PersonName, Receiver}
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSExportTopLevel

/** Draws the card at given times for `tools/stills`, which compares the pictures with the approved mock-up and makes the
  * preview picture of the links. It is a module of its own, and the site does not load it.
  */
object Stills {

  private def cardOf(language: Language, from: String, to: String): Option[NewYearCard] =
    PersonName
      .fromInput(from)
      .map(
        NewYearCard(_, PersonName.fromInput(to).map(Receiver(_, language.defaultGreeting)), language, CardYear.Latest)
      )

  /** Gives a function that draws the moment `t`, with the time `amb` of the small movements. */
  @JSExportTopLevel("painter", moduleID = "stills")
  def painter(
    canvas: dom.HTMLCanvasElement,
    width: Double,
    height: Double,
    density: Double,
    code: String,
    from: String,
    to: String,
    smooth: Boolean,
  ): js.Function2[Double, Double, Unit] = {
    val language = Language.parse(code).getOrElse(Languages.English.language)
    val card     = cardOf(language, from, to)
    val content  = CardContent.of(language, CardYear.Latest, card)
    CardPainter.make(canvas) match {
      case Left(error) =>
        dom.console.error(error)
        (_, _) => ()
      case Right(made) =>
        made.resize(width, height, density, 1)
        (0 until (if (smooth) 3 else 0)).foreach { _ =>
          val _ = made.prepare()
        }
        (t, amb) => {
          val _ = made.draw(t, amb, content, if (smooth) Effort.Smooth else Effort.Exact)
        }
    }
  }
}
