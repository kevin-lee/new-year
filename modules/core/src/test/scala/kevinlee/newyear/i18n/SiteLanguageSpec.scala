package kevinlee.newyear.i18n

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object SiteLanguageSpec extends Properties {

  override def tests: List[Test] = List(
    example("the site has English first, and its languages can be the ones of a message", languages),
    example("the languages of a message are in the alphabetical order of their English names", order),
    example("the choice of the visitor comes before the languages of the browser", stored),
    example("with no choice, the site takes the first language of the browser that it has, or English", browser),
    example("the closest language has the most parts in common", closest),
    example("the site knows the other codes that browsers use for a language", otherCodes),
    example("a greeting changes to the one with the same id, or to the default one", greetings),
    example("a template takes any text as it is", templates),
  )

  private def chosen(stored: Option[String], browser: String*): String =
    SiteLanguage.choose(stored, browser.toList).language.code

  def languages: Result = Result.all(
    List(
      Languages.sites.headOption.map(_.language.nativeName) ==== "English".some,
      SiteLanguage.parse("ko").map(_.language.nativeName) ==== "한국어".some,
      // The site can use each of its languages for a message too.
      Languages.sites.map(_.language).filterNot(Languages.all.contains) ==== Nil,
    )
  )

  def order: Result = {
    val names = Languages.all.map(_.englishName)
    Result.all(List(names ==== names.sortBy(_.toLowerCase), names.contains("Korean") ==== true))
  }

  def stored: Result = Result.all(
    List(
      chosen("ko".some, "en-AU") ==== "ko",
      chosen("en".some, "ko-KR") ==== "en",
      chosen("xx".some, "ko-KR") ==== "ko",
    )
  )

  def browser: Result = Result.all(
    List(
      chosen(none, "ko-KR", "en-US") ==== "ko",
      chosen(none, "KO") ==== "ko",
      chosen(none, "xx", "ko") ==== "ko",
      chosen(none, "en-AU", "ko") ==== "en",
      chosen(none, "xx") ==== "en",
      chosen(none, "") ==== "en",
      chosen(none) ==== "en",
    )
  )

  def closest: Result = {
    val codes = List("en", "pt-BR", "pt-PT", "zh-Hans", "zh-Hant-HK", "zh-Hant-TW")
    List("zh-TW", "zh-HK", "zh-CN", "zh", "zh-Hant", "pt-PT", "pt", "en-GB", "k", "ko").map(
      SiteLanguage.closest(codes, _)
    ) ==== List(
      "zh-Hant-TW".some,
      "zh-Hant-HK".some,
      "zh-Hans".some,
      "zh-Hans".some,
      "zh-Hant-HK".some,
      "pt-PT".some,
      "pt-BR".some,
      "en".some,
      none,
      none,
    )
  }

  /** Old codes, Norwegian, and the regions that tell the script. */
  def otherCodes: Result = Result.all(
    List(
      "no"         -> "nb",
      "nn-NO"      -> "nb",
      "nb-NO"      -> "nb",
      "tl"         -> "fil",
      "iw-IL"      -> "he",
      "in"         -> "id",
      "pa"         -> "pa-Guru",
      "pa-IN"      -> "pa-Guru",
      "pa-PK"      -> "pa-Arab",
      "pa-Arab-PK" -> "pa-Arab",
      "zh-CN"      -> "zh-Hans",
      "zh-SG"      -> "zh-Hans",
      "zh-MO"      -> "zh-Hant-HK",
      "zh-TW"      -> "zh-Hant-TW",
      "sr"         -> "sr-Cyrl",
      "fr-CA"      -> "fr",
    ).map { case (code, expected) => (code -> chosen(none, code, "en")) ==== (code -> expected) }
  )

  def greetings: Result = Language.parse("ko").fold(Result.failure) { korean =>
    val english = Languages.English.language
    Result.all(
      List(
        english.greeting("name").map(korean.greetingLike(_).text.value) ==== "{name},".some,
        korean.greetingLike(english.defaultGreeting).id ==== "to",
        korean.greeting("respectful").map(english.greetingLike(_).id) ==== "dear".some,
      )
    )
  }

  def templates: Result =
    List("Emma", "$1 \\ {name}", "").map(Template("Dear {name},").fill) ====
      List("Dear Emma,", "Dear $1 \\ {name},", "Dear ,")
}
