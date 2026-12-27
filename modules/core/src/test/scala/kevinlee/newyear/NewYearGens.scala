package kevinlee.newyear

import hedgehog.*
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.{Greeting, Language, Languages}
import kevinlee.newyear.model.*

object NewYearGens {

  /** Parts of names in many scripts, with accents, emoji of several code points, and characters that JSON or an address escapes. */
  private val Parts: List[String] = List(
    "Kevin",
    "Emma",
    "케빈",
    "지우",
    "Zoë",
    "José",
    "Ñandú",
    "Иван",
    "Ελένη",
    "محمد",
    "さくら",
    "王小明",
    "नेहा",
    "O'Brien",
    "\"Bob\"",
    "<b>",
    "\\",
    "#/m/",
    "?a=1&b",
    "100%",
    "🎄",
    "👩‍👩‍👧",
    "👍🏽",
    "🇰🇷",
  )

  val genName: Gen[PersonName] =
    Gen
      .elementUnsafe(Parts)
      .list(Range.linear(1, 6))
      .map(parts => PersonName.fromInput(parts.mkString(" ")).getOrElse(PersonName.unsafeFrom("Emma")))

  val genLanguage: Gen[Language] = Gen.elementUnsafe(Languages.all)

  def genGreeting(language: Language): Gen[Greeting] = Gen.elementUnsafe(language.message.greetings.toList)

  def genReceiver(language: Language): Gen[Receiver] =
    for {
      name     <- genName
      greeting <- genGreeting(language)
    } yield Receiver(name, greeting)

  /** A card with a receiver, or for anyone, in any language. */
  val genCard: Gen[NewYearCard] =
    for {
      language <- genLanguage
      from     <- genName
      to       <- genReceiver(language).option
      year     <- Gen.elementUnsafe(CardYear.all)
    } yield NewYearCard(from, to, language, year)
}
