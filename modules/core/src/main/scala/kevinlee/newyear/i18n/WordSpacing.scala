package kevinlee.newyear.i18n

import cats.derived.*
import cats.{Eq, Show}

/** Whether a language has a space between its words. A browser starts a new line at a space. With no spaces, it can also start
  * one in the middle of a word. The languages in the folder `i18n` have it from the type with the same name in `languages`.
  */
enum WordSpacing derives Eq, Show {
  case Spaced

  /** The words are next to each other, and a space is only between parts of a sentence. */
  case Joined
}
