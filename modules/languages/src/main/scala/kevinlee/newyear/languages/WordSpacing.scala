package kevinlee.newyear.languages

import cats.derived.*
import cats.{Eq, Show}

/** Whether a language has a space between its words. It tells what a `|` in a language file is, see [[LanguageFile]]. */
enum WordSpacing derives Eq, Show {
  case Spaced

  /** The words are next to each other, and a space is only between parts of a sentence. */
  case Joined
}

object WordSpacing {

  /** The first parts of the codes of the languages with no spaces between the words: Japanese, Chinese, Cantonese,
    * Taiwanese Hokkien, Thai, Lao, Khmer and Burmese.
    */
  private val JoinedLanguages: Set[String] = Set("ja", "zh", "yue", "nan", "th", "lo", "km", "my")

  /** The spacing of the language with this code, for example `zh-Hant-TW`. */
  def of(code: String): WordSpacing =
    if (code.split('-').headOption.exists(JoinedLanguages.contains)) WordSpacing.Joined else WordSpacing.Spaced
}
