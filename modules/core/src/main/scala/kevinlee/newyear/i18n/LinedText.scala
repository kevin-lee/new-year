package kevinlee.newyear.i18n

import refined4s.*
import refined4s.modules.cats.derivation.*

type LinedText = LinedText.Type

/** A text of the message with a `|` at each place where a new line starts. The `|` is only a mark: when the text on 1 line has
  * a space at this place, the space is there too. Some languages, for example Japanese, have none. It has its own type, so
  * nobody shows the `|`.
  */
object LinedText extends Newtype[String], CatsEqShow[String] {

  extension (text: LinedText) {

    /** The parts between the marks. A part keeps the space at its end. */
    def pieces: List[String] = text.value.split('|').toList

    def lines: List[String] = text.pieces.map(_.trim)

    /** The text on 1 line. */
    def plain: String = text.pieces.mkString
  }
}
