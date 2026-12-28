package kevinlee.newyear.model

import cats.syntax.all.*

import scala.annotation.tailrec

/** Splits a text into the characters that a reader sees. An emoji of several code points, a flag,
  * and a letter with its accents are each one character.
  *
  * Java and the browser have different tools for this, so these are the rules of Unicode (UAX 29)
  * that names need, as a pure function for both.
  */
object Graphemes {

  val Joiner: Int = 0x200d

  /** The sign that keeps 2 letters apart that would join, for example in Persian. It has no width. */
  private val NonJoiner: Int = 0x200c

  /** The signs of Khmer and Burmese that put the next letter below the letter before them. */
  private val Stackers: List[Int] = List(0x17d2, 0x1039)

  /** The signs that take the vowel of a letter away: in Devanagari, Bengali, Gurmukhi, Gujarati, Oriya, Telugu, Kannada,
    * Malayalam and Sinhala. The next letter then joins. The one of Tamil is not here, because it is a dot above the letter.
    */
  val VowelKillers: Set[Int] = Set(0x094d, 0x09cd, 0x0a4d, 0x0acd, 0x0b4d, 0x0c4d, 0x0ccd, 0x0d4d, 0x0dca)

  /** The vowels of Thai and Lao that have a part above the letter before them. Unicode has them as letters. */
  private val VowelsWithSign: List[Int] = List(0x0e33, 0x0eb3)

  private def isFlagPart(code: Int): Boolean = code >= 0x1f1e6 && code <= 0x1f1ff

  /** An emoji, or a sign that can be a part of one, such as a heart or an arrow. The browser build does not know the newest
    * emoji, so all the code points of the emoji blocks count.
    */
  private def isPicture(code: Int): Boolean =
    Character.getType(code) === Character.OTHER_SYMBOL.toInt ||
      (code >= 0x2190 && code <= 0x21ff) ||
      (code >= 0x1f000 && code <= 0x1faff)

  /** Whether `code` belongs to the character before it, which ends with a joiner. Emoji join, and letters join after a sign
    * that takes the vowel away. Any other letter is a new character, so a joiner cannot hide the length of a text.
    *
    * `character` has its code points, the last one first.
    */
  private def joinsAfterJoiner(character: List[Int], code: Int): Boolean =
    character.headOption.contains_(Joiner) && (
      (isPicture(code) && character.lastOption.exists(isPicture)) ||
        (Character.isLetter(code) && character.dropWhile(_ === Joiner).headOption.exists(VowelKillers.contains))
    )

  /** A code point that belongs to the character before it. */
  private def extendsBefore(code: Int): Boolean = {
    val kind = Character.getType(code)
    code === Joiner ||
    code === NonJoiner ||
    VowelsWithSign.contains(code) ||
    (code >= 0xfe00 && code <= 0xfe0f) ||
    (code >= 0x1f3fb && code <= 0x1f3ff) ||
    (code >= 0xe0020 && code <= 0xe007f) ||
    kind === Character.NON_SPACING_MARK.toInt ||
    kind === Character.ENCLOSING_MARK.toInt ||
    kind === Character.COMBINING_SPACING_MARK.toInt
  }

  def codePoints(text: String): List[Int] = {
    @tailrec
    def loop(index: Int, acc: List[Int]): List[Int] =
      if (index >= text.length) acc.reverse
      else {
        val code = text.codePointAt(index)
        loop(index + Character.charCount(code), code :: acc)
      }
    loop(0, Nil)
  }

  def textOf(codes: List[Int]): String = codes.map(code => new String(Character.toChars(code))).mkString

  def split(text: String): List[String] = {
    // Each character is a list of its code points, the last one first.
    val characters = codePoints(text).foldLeft(List.empty[List[Int]]) {
      case (current :: done, code)
          if extendsBefore(code) || joinsAfterJoiner(current, code) || current.headOption.exists(Stackers.contains) ||
            (isFlagPart(code) && current.sizeIs == 1 && current.forall(isFlagPart)) =>
        (code :: current) :: done
      case (done, code) => List(code) :: done
    }
    characters.reverse.map(codes => textOf(codes.reverse))
  }
}
