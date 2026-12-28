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
    property("each text up to the limit has a code, and each longer text has none", limit),
    example("names with 40 letters have a code, and names with 40 family emoji have none", names),
  )

  /** The most characters that a code of the largest size holds at level M. */
  private val MaxLength: Int = 2331

  private def hasCode(text: String): Boolean = QrCode.codeOf(text).exists(_.getModuleCount() > 0)

  def limit: Property =
    for {
      length <- Gen
                  .frequency1(
                    1 -> Gen.int(Range.linear(1, MaxLength + 600)),
                    1 -> Gen.int(Range.linear(MaxLength - 2, MaxLength + 2)),
                  )
                  .forAll
    } yield hasCode("a" * length) ==== (length <= MaxLength)

  /** The link of a card with the name `character` * 40 for both persons. */
  private def linkOf(character: String): String = {
    val name    = PersonName.unsafeFrom(character * PersonName.MaxLength)
    val english = Languages.English.language
    CardAddress
      .AfterHash
      .of(
        "https://new-year.kevinly.dev/",
        NewYearCard(name, Receiver(name, english.defaultGreeting).some, english, CardYear.Year2027),
      )
  }

  def names: Result = Result.all(
    List(
      hasCode(linkOf("a")) ==== true,
      hasCode(linkOf("한")) ==== true,
      hasCode(linkOf("👨‍👩‍👧‍👦")) ==== false,
    )
  )
}
