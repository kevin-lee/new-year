package kevinlee.newyear.i18n

import refined4s.*
import refined4s.modules.cats.derivation.*

type LinedText = LinedText.Type

/** A text of the message with a `|` at each place where a new line starts. It has its own type, so nobody shows the `|`. */
object LinedText extends Newtype[String], CatsEqShow[String] {

  extension (text: LinedText) {

    def lines: List[String] = text.value.split('|').toList

    /** The text on 1 line. */
    def plain: String = text.lines.mkString(" ")
  }
}
