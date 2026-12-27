package kevinlee.newyear.util

import cats.effect.IO
import cats.syntax.all.*
import kevinlee.newyear.i18n.Language
import kevinlee.newyear.message.{HanFont, MessageFont, MessageLayout}
import kevinlee.newyear.model.NewYearCard

import scala.scalajs.js

/** Loads the style sheets of the large fonts, when a message needs them. The style sheets only tell the browser where the
  * parts of the fonts are, and the browser then loads the parts for the characters on the page.
  */
object FontService {

  // Vite makes a file of each of these style sheets. A second `import` of a file does not wait until the first one is
  // done, so there is 1 promise for each file, and everybody waits for it.
  private lazy val klee: js.Promise[js.Any]   = js.`import`[js.Any]("/static/styles/font-klee.css")
  private lazy val wenkai: js.Promise[js.Any] = js.`import`[js.Any]("/static/styles/font-wenkai.css")

  private def sheet(han: HanFont): js.Promise[js.Any] = han match {
    case HanFont.Japanese => klee
    case HanFont.Traditional | HanFont.Simplified => wenkai
  }

  /** With no network, the message shows in a font of the device. */
  def load(font: MessageFont): IO[Unit] =
    font.han.traverse_(han => IO.fromPromise(IO(sheet(han))).void).handleError(_ => ())

  /** The texts of the drawing that are the same in each card, with their fonts. */
  private val Signs: List[(String, String)] = List(
    "400 40px 'Gochi Hand'"  -> "2026",
    "400 40px 'Sign Hand'"   -> "서울 보신각 제야의 종 새해 복 많이 받으세요.",
    "800 40px 'Sign Number'" -> "31",
    "700 40px 'Sign Serif'"  -> "閣信普XIV",
  )

  private def ready(font: String, text: String): IO[Unit] =
    IO.fromPromise(
      IO(js.Dynamic.global.document.fonts.load(font, text).asInstanceOf[js.Promise[js.Any]])
    ) // scalafix:ok DisableSyntax.asInstanceOf
      .void
      .handleError(_ => ())

  /** Waits until the browser has the fonts of the signs. A canvas does not draw a text again when its font comes late. */
  val loadSigns: IO[Unit] = Signs.parTraverse_ { case (font, text) => ready(font, text) }

  /** Loads the fonts for the texts of a card. */
  def loadFor(language: Language, card: Option[NewYearCard]): IO[Unit] = {
    val names = card.toList.flatMap(found => found.from :: found.to.toList.map(_.name))
    val font  = MessageFont.of(language, names)
    val texts = names.map(_.value) ++ card.toList.flatMap(MessageLayout.textOf) ++ calendarTexts(language)
    val all   = texts.mkString(" ")
    load(font) *> font.familiesFor(all).parTraverse_(family => ready(s"400 40px '$family'", all))
  }

  private def calendarTexts(language: Language): List[String] = {
    val texts = language.calendar
    List(texts.december, texts.january).map(_.value) ++
      List(texts.sunday, texts.monday, texts.tuesday, texts.wednesday, texts.thursday, texts.friday, texts.saturday)
  }
}
