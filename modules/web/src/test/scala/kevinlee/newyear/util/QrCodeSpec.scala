package kevinlee.newyear.util

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.Languages
import kevinlee.newyear.model.{CardAddress, NewYearCard, PersonName, Receiver}

/** Tests of [[QrCode.codeOf]] with the real library, in Node.js. */
object QrCodeSpec extends Properties {

  override def tests: List[Test] = List(
    example("the largest code has 141 squares in a row", largest),
    property("each text up to the limit has a code, and each longer text has none", limit),
    example("names with 40 letters or 20 family emoji have a code, and names with more family emoji have none", names),
  )

  /** The most characters that a code with 141 squares in a row holds at level M. */
  private val MaxLength: Int = 1452

  /** The most characters that the library can put in a code at level M. For a longer text, it throws an error. */
  private val LibraryMaxLength: Int = 2331

  private def hasCode(text: String): Boolean = QrCode.codeOf(text).exists(_.getModuleCount() > 0)

  def largest: Result = QrCode.codeOf("a" * MaxLength).map(_.getModuleCount()) ==== Some(141)

  def limit: Property =
    for {
      length <- Gen
                  .frequency1(
                    1 -> Gen.int(Range.linear(1, LibraryMaxLength + 600)),
                    1 -> Gen.int(Range.linear(MaxLength - 2, MaxLength + 2)),
                    1 -> Gen.int(Range.linear(LibraryMaxLength - 2, LibraryMaxLength + 2)),
                  )
                  .forAll
    } yield hasCode("a" * length) ==== (length <= MaxLength)

  /** The link of a card with the name `character` * `count` for both persons. */
  private def linkOf(character: String, count: Int): String = {
    val name    = PersonName.unsafeFrom(character * count)
    val english = Languages.English.language
    CardAddress
      .AfterHash
      .of(
        "https://new-year.kevinly.dev/",
        NewYearCard(name, Receiver(name, english.defaultGreeting).some, english, CardYear.Year2027),
      )
  }

  def names: Result = {
    val family = "👨‍👩‍👧‍👦"
    Result.all(
      List(
        hasCode(linkOf("a", PersonName.MaxLength)) ==== true,
        hasCode(linkOf("한", PersonName.MaxLength)) ==== true,
        hasCode(linkOf(family, 20)) ==== true,
        hasCode(linkOf(family, 21)) ==== false,
        hasCode(linkOf(family, PersonName.MaxLength)) ==== false,
      )
    )
  }
}
