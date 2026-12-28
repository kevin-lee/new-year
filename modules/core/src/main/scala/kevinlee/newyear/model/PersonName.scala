package kevinlee.newyear.model

import cats.syntax.all.*
import refined4s.*
import refined4s.modules.cats.derivation.*

type PersonName = PersonName.Type

/** The name of a sender or of a receiver, in any script. It is one line with 1 to
  * [[PersonName.MaxLength]] characters and at most [[PersonName.MaxCodePoints]] code points. At least
  * one character is visible. It has no control characters, no marks that change the direction of the
  * text around it, and no hidden characters that a name does not need.
  */
object PersonName extends Refined[String], CatsEqShow[String] {

  val MaxLength: Int = 40

  /** One character can have any number of accents or of joined emoji, so [[MaxLength]] alone does not
    * limit the size of a name. The longest standard emoji has 10 code points.
    */
  val MaxCodePoints: Int = MaxLength * 10

  override def invalidReason(a: String): String =
    expectedMessage(
      "a name on one line with 1 to 40 characters, at least 1 visible character and no useless hidden characters"
    )

  override def predicate(a: String): Boolean = tidy(a) === a && Graphemes.codePoints(a).exists(isVisible)

  private def isIn(ranges: List[Range], code: Int): Boolean = ranges.exists(_.contains(code))

  private val DirectionMarks: List[Range] =
    List(0x061c to 0x061c, 0x200e to 0x200f, 0x202a to 0x202e, 0x2066 to 0x2069)

  /** The hidden characters with no use in a name, for example the soft hyphen and the space with no width. */
  private val Useless: List[Range] =
    List(0x00ad to 0x00ad, 0x200b to 0x200b, 0x2060 to 0x2064, 0x206a to 0x206f, 0xfeff to 0xfeff)

  /** The letters and the Braille pattern that show only an empty place. */
  private val Blanks: List[Int] = List(0x2800, 0x3164, 0xffa0)

  /** The characters that show nothing alone, but that a script or an emoji needs. They are the ones that Unicode calls
    * "default ignorable" and that [[tidy]] keeps, and the marks for notes between lines (U+FFF9 to U+FFFB).
    */
  private val HiddenAlone: List[Range] = List(
    0x034f to 0x034f,
    0x115f to 0x1160,
    0x17b4 to 0x17b5,
    0x180b to 0x180f,
    0x200c to 0x200d,
    0x2065 to 0x2065,
    0xfe00 to 0xfe0f,
    0xfff0 to 0xfffb,
    0x1bca0 to 0x1bca3,
    0x1d173 to 0x1d17a,
    0xe0000 to 0xe0fff,
  )

  private def isSpace(code: Int): Boolean =
    Character.isISOControl(code) || Character.isWhitespace(code) || Character.isSpaceChar(code) || Blanks.contains(code)

  private def isVisible(code: Int): Boolean = !isSpace(code) && !isIn(HiddenAlone, code)

  private def tidy(raw: String): String = {
    val codes  = Graphemes.codePoints(raw).filterNot(code => isIn(DirectionMarks, code) || isIn(Useless, code))
    val spaced = Graphemes.textOf(codes.map(code => if (isSpace(code)) ' '.toInt else code))
    val line   = spaced.split(' ').toList.filter(_.nonEmpty).mkString(" ")
    val short  = Graphemes.textOf(Graphemes.codePoints(line).take(MaxCodePoints))
    Graphemes.split(short).take(MaxLength).mkString.trim
  }

  /** The name in what a visitor typed, or no name when nothing visible is left. The page gives the text in
    * the composed form of Unicode (NFC), because only the browser has a function for it.
    */
  def fromInput(raw: String): Option[PersonName] = PersonName.from(tidy(raw)).toOption
}
