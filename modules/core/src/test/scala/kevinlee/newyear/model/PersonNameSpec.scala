package kevinlee.newyear.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.NewYearGens

object PersonNameSpec extends Properties {

  override def tests: List[Test] = List(
    example("a name is on one line, with single spaces", oneLine),
    example("a name has no hidden marks that change the direction of the text", noDirectionMarks),
    example("an empty input gives no name", noName),
    example("a long name keeps its first 40 characters, and an emoji is one character", longName),
    example("a name with no visible character is no name", invisible),
    example("a name loses the hidden characters that it does not need", noUselessMarks),
    example("a blank letter in a name is a space", blanks),
    example("the hidden characters that a script or an emoji needs stay in a name", neededMarks),
    example("letters with a joiner between them are each one character of a long name", joinedLetters),
    example("a name has at most 400 code points, also with many accents on a letter", manyAccents),
    example("40 of the longest emoji are a name", longestEmoji),
    property("a name stays the same when it is read again", stable),
    property("any text gives no name, or a visible name in the limits that stays the same", anyText),
    example("a name is still visible when the limit of 400 code points cuts a letter from its mark", cutMark),
    example("emoji, flags and letters with marks are one character each", graphemes),
    property("the characters of a text are the whole text", graphemesKeepAll),
  )

  private def text(raw: String): Option[String] = PersonName.fromInput(raw).map(_.value)

  def oneLine: Result = text("  Emma \n  Rose\t ") ==== "Emma Rose".some

  def noDirectionMarks: Result = Result.all(
    List(
      text("a\u202Eb\u0000c") ==== "ab c".some,
      // The Arabic letter mark.
      text("محمد\u061C") ==== "محمد".some,
    )
  )

  def noName: Result = Result.all(List("", "   ", "\n\t", "\u202E").map(raw => text(raw) ==== none[String]))

  def longName: Result = Result.all(
    List("가", "👩‍👩‍👧", "🇰🇷", "x").map(one => text(one * 60) ==== (one * PersonName.MaxLength).some)
  )

  /** Characters that show nothing alone: spaces and joiners, blank letters, and the signs that change another character. */
  private val Invisible: List[String] = List(
    "\u00AD",
    "\u034F",
    "\u061C",
    "\u115F",
    "\u1160",
    "\u17B4",
    "\u180B",
    "\u180E",
    "\u200B",
    "\u200C",
    "\u200D",
    "\u2060",
    "\u2064",
    "\u2065",
    "\u206A",
    "\u206F",
    "\u2800",
    "\u3164",
    "\uFE0F",
    "\uFEFF",
    "\uFFA0",
    "\uFFF0",
    "\uFFF9",
    // U+1BCA0, U+1D173, U+E0067 and U+E0100
    "\uD82F\uDCA0",
    "\uD834\uDD73",
    "\uDB40\uDC67",
    "\uDB40\uDD00",
  )

  def invisible: Result = Result.all(
    (Invisible.mkString :: Invisible).flatMap(one =>
      List(one, one * 60, " " + one + " ").map(raw => text(raw) ==== none[String])
    )
  )

  def noUselessMarks: Result = Result.all(
    List("\u00AD", "\u200B", "\u2060", "\u2064", "\u206A", "\u206F", "\uFEFF").flatMap { mark =>
      List(
        text("Em" + mark + "ma") ==== "Emma".some,
        // They do not use the places of the visible characters.
        text(mark * 60 + "Emma") ==== "Emma".some,
      )
    }
  )

  def blanks: Result = Result.all(
    List("\u3164", "\uFFA0", "\u2800").map(blank => text(blank + "Emma" + blank * 2 + "Rose") ==== "Emma Rose".some)
  )

  def neededMarks: Result = Result.all(
    List(
      // Persian and Sinhala
      "می\u200cکنم",
      "ශ්\u200dරී",
      // A Japanese family name with its own shape of the first character (U+E0100)
      "葛\uDB40\uDD00城",
      // The flag of England, a heart, and old Korean letters
      "🏴󠁧󠁢󠁥󠁮󠁧󠁿",
      "❤️",
      "\u1102\u1160\u115F\u1161",
    ).map(name => text(name) ==== name.some)
  )

  def joinedLetters: Result = Result.all(
    List("a", "가", "م", "1").map(letter =>
      text((letter + "\u200D") * 3000) ==== ((letter + "\u200D") * PersonName.MaxLength).some
    )
  )

  def manyAccents: Result = Result.all(
    List(
      text("a" + "\u0301" * 3000) ==== ("a" + "\u0301" * 399).some,
      text(("a" + "\u0301" * 99) * 40) ==== (("a" + "\u0301" * 99) * 4).some,
      // Code points, not the 2 parts of a character in a string.
      text("👩\u200D" * 3000).map(_.length) ==== 600.some,
    )
  )

  // A kiss of 2 persons with skin colors has 10 code points.
  def longestEmoji: Result = {
    val kiss = "👩🏽‍❤️‍💋‍👨🏽"
    Result.all(
      List(
        Graphemes.codePoints(kiss).length ==== 10,
        text(kiss * PersonName.MaxLength) ==== (kiss * PersonName.MaxLength).some,
      )
    )
  }

  def stable: Property =
    for {
      name <- NewYearGens.genName.forAll
    } yield PersonName.fromInput(name.value) ==== name.some

  private val Visible: List[String] = List("a", "가", "م", "ක්", "👩", "🇰", "\u0301")

  /** The first code point of each text of [[Visible]]. The limit of 400 code points can cut the mark after it. */
  private val VisibleStarts: List[String] = Visible.map(one => Graphemes.textOf(Graphemes.codePoints(one).take(1)))

  private def noNameOrVisibleInLimits(raw: String): Result =
    text(raw).fold(Result.success) { name =>
      Result.all(
        List(
          text(name) ==== name.some,
          Result.assert(Graphemes.split(name).sizeIs <= PersonName.MaxLength),
          Result.assert(Graphemes.codePoints(name).sizeIs <= 400),
          Result.assert(VisibleStarts.exists(name.contains)),
        )
      )
    }

  def anyText: Property =
    for {
      parts <- Gen
                 .choice1(
                   Gen.elementUnsafe(Invisible),
                   Gen.elementUnsafe(Visible ++ List(" ", "\n", "\u202E")),
                 )
                 .flatMap(part => Gen.int(Range.constant(1, 300)).map(part * _))
                 .list(Range.constant(0, 6))
                 .forAll
    } yield noNameOrVisibleInLimits(parts.mkString)

  // The Sinhala letter has 2 code points, and its mark is the last one.
  def cutMark: Result = {
    val hidden = "\u034F" * 200 + "\u115F" * 20 + "\u17B4" * 179
    Result.all(
      List(
        Graphemes.codePoints(hidden).length ==== 399,
        text(hidden + "ක්") ==== (hidden + "ක").some,
        noNameOrVisibleInLimits(hidden + "ක්"),
        // With 1 code point less before it, the letter keeps its mark.
        text(hidden.drop(1) + "ක්") ==== (hidden.drop(1) + "ක්").some,
      )
    )
  }

  def graphemes: Result =
    Graphemes.split("a👩‍👩‍👧👍🏽🇰🇷🇯🇵नि가❤️") ==== List("a", "👩‍👩‍👧", "👍🏽", "🇰🇷", "🇯🇵", "नि", "가", "❤️")

  def graphemesKeepAll: Property =
    for {
      name <- NewYearGens.genName.forAll
    } yield Result.all(
      List(
        Graphemes.split(name.value).mkString ==== name.value,
        Result.assert(Graphemes.split(name.value).forall(_.nonEmpty)),
      )
    )
}
