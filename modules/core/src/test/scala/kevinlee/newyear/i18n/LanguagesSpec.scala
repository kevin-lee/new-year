package kevinlee.newyear.i18n

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

/** The real language files. `LanguageFile` checks the form of each file, and these tests check what the card needs. */
object LanguagesSpec extends Properties {

  override def tests: List[Test] = List(
    example("each language keeps its code and the ids of its greetings, because the links have them", links),
    example("only English and Korean have the texts of the site", sites),
    example("a message has few lines, so that it fits the picture", lines),
    example("10 languages have no space between the words", joined),
    example("32 languages show the sender as typed, and the others add their own words", senderAsTyped),
  )

  /** Do not change or remove a code or an id. A link has them, so people could not open the cards that they got. */
  private val InLinks: List[(String, String)] = List(
    "ar"          -> "to dear-f dear-m respectful-f respectful-m name",
    "az"          -> "dear respectful name",
    "bg"          -> "to dear-f dear-m respectful-f respectful-m name",
    "bn"          -> "dear respectful name",
    "ca"          -> "hello dear-f dear-m respectful-f respectful-m name",
    "cs"          -> "to name",
    "da"          -> "dear hello name",
    "de"          -> "hello dear-f dear-m respectful name",
    "el"          -> "to name",
    "en"          -> "dear name",
    "es"          -> "hello dear-f dear-m respectful-f respectful-m name",
    "et"          -> "dear respectful name",
    "fa"          -> "dear respectful name",
    "fi"          -> "hello dear respectful name",
    "fil"         -> "to dear name",
    "fr"          -> "to dear-f dear-m hello name",
    "ga"          -> "to name",
    "gu"          -> "dear respectful name",
    "he"          -> "hello dear-f dear-m name",
    "hi"          -> "dear respectful name",
    "hr"          -> "to name",
    "hu"          -> "dear respectful name",
    "hy"          -> "dear respectful name",
    "id"          -> "to respectful name",
    "is"          -> "hello dear-f dear-m name",
    "it"          -> "to dear-f dear-m respectful name",
    "ja"          -> "polite respectful name",
    "ka"          -> "to name",
    "kk"          -> "dear hello name",
    "km"          -> "to dear name",
    "kn"          -> "dear respectful name",
    "ko"          -> "to respectful name",
    "lo"          -> "to respectful name",
    "lt"          -> "to name",
    "lv"          -> "to name",
    "mk"          -> "to dear-f dear-m respectful-f respectful-m name",
    "ml"          -> "dear respectful name",
    "mn-Cyrl"     -> "hello respectful name",
    "mr"          -> "dear respectful name",
    "ms"          -> "to respectful name",
    "my"          -> "to dear name",
    "nan-Hant-TW" -> "hello dear respectful name",
    "nb"          -> "dear hello name",
    "ne"          -> "dear respectful name",
    "nl"          -> "dear warm name",
    "pa-Arab"     -> "polite dear-f dear-m respectful name",
    "pa-Guru"     -> "polite dear-f dear-m respectful name",
    "pl"          -> "to name",
    "pt-BR"       -> "hello dear-f dear-m respectful-f respectful-m name",
    "pt-PT"       -> "hello dear-f dear-m respectful-f respectful-m name",
    "ro"          -> "to dear respectful-f respectful-m name",
    "ru"          -> "hello dear-f dear-m respectful-f respectful-m name",
    "si"          -> "dear respectful name",
    "sk"          -> "hello dear-f dear-m respectful name",
    "sl"          -> "hello dear-f dear-m name",
    "sq"          -> "hello dear-f dear-m respectful-f respectful-m name",
    "sr-Cyrl"     -> "to name",
    "sv"          -> "hello dear name",
    "ta"          -> "dear respectful name",
    "te"          -> "dear respectful name",
    "th"          -> "dear respectful name",
    "tr"          -> "dear respectful name",
    "uk"          -> "to name",
    "ur"          -> "to respectful-f respectful-m name",
    "uz-Latn"     -> "dear warm name",
    "vi"          -> "to respectful name",
    "yue-Hant-HK" -> "dear hello name",
    "zh-Hans"     -> "dear respectful name",
    "zh-Hant-HK"  -> "dear respectful name",
    "zh-Hant-TW"  -> "dear respectful name",
  )

  def links: Result = {
    val codes = InLinks.map { case (code, _) => code }
    Result.all(
      (Languages.all.map(_.code).sorted ==== codes.sorted) :: InLinks.map {
        case (code, ids) =>
          val found = Language.parse(code).map(_.message.greetings.toList.map(_.id).mkString(" "))
          (code -> found) ==== (code -> Some(ids))
      }
    )
  }

  def sites: Result = Languages.sites.map(_.language.code) ==== List("en", "ko")

  def joined: Result = Languages.all.filter(_.spacing === WordSpacing.Joined).map(_.code).sorted ====
    List("ja", "km", "lo", "my", "nan-Hant-TW", "th", "yue-Hant-HK", "zh-Hans", "zh-Hant-HK", "zh-Hant-TW")

  def lines: Result = Result.all(Languages.all.map { language =>
    val message = language.message
    val tooMany = List(
      ("newYear", message.newYear, 1),
      ("newYearTall", message.newYearTall, 3),
      ("wish", message.wish, 3),
      ("wishTall", message.wishTall, 5),
    ).collect { case (name, text, most) if text.lines.sizeIs > most => name }
    (language.code -> tooMany) ==== (language.code -> Nil)
  })

  /** In these languages, a fixed word is wrong for some receivers, or it blocks a usual ending such as `Love, Noah`. */
  def senderAsTyped: Result =
    Languages.all.filter(_.message.signature.value === "{sender}").map(_.code).sorted ====
      List(
        List(
          "ar",
          "bg",
          "cs",
          "da",
          "de",
          "en",
          "es",
          "fil",
          "he",
          "hu",
          "hy",
          "id",
          "it",
          "ja",
          "km",
          "ko",
          "lo",
          "mk"
        ),
        List("mn-Cyrl", "nan-Hant-TW", "pt-BR", "pt-PT", "ro", "ru", "sk", "sl", "th", "vi", "yue-Hant-HK", "zh-Hans"),
        List("zh-Hant-HK", "zh-Hant-TW"),
      ).flatten
}
