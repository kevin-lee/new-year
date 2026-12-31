package kevinlee.newyear.languages

import cats.data.NonEmptyList
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

import java.nio.file.Files

object LanguagesSourceSpec extends Properties {

  override def tests: List[Test] = List(
    example("each language has an object with its texts, and a text with a placeholder is a template", code),
    example("a language with no texts about the libraries takes the English ones", libraries),
    example("the example of a signature is an option", signatureExample),
    example("each language tells whether it has a space between its words", spacing),
    example("the name of the object comes from the code of the language", names),
    example("a literal escapes the characters that have a meaning in Scala", literals),
    example("the generator writes the file, or tells the errors and writes nothing", generates),
  )

  private val english: LanguageFile = LanguageFile(
    "en",
    "English",
    "English",
    List(NamedText("name", "{name},")),
    List(NamedText("wish", "Be \"warm\".")),
    List(
      Section("places", List(NamedText("seoul", "Seoul"))),
      Section("buttons", List(NamedText("skip", "Skip"))),
    ),
    List(Section("form", List(NamedText("title", "Send")))).some,
  )

  def code: Result = {
    val source                    = LanguagesSource.of(
      NonEmptyList.of(
        english,
        english.copy(code = "zh-Hant-TW", englishName = "Chinese (Traditional, Taiwan)", site = none)
      )
    )
    def has(part: String): Result = Result.assert(source.contains(part)).log(s"no $part in\n$source")
    Result.all(
      List(
        has("private object LanguageEn {"),
        has("private object LanguageZhHantTw {"),
        has("""englishName = "Chinese (Traditional, Taiwan)","""),
        has("""Greeting("name", Template("{name},")),"""),
        has("""wish = LinedText("Be \"warm\"."),"""),
        has("    places = PlacesTexts(\n      seoul = \"Seoul\",\n    ),"),
        has("    buttons = ButtonsTexts(\n      skip = \"Skip\",\n    ),"),
        has("form = SiteTexts.Form(\n        title = \"Send\",\n      ),"),
        has("val English: SiteLanguage = LanguageEn.site"),
        has("val all: List[Language] = List(\n    LanguageZhHantTw.language,\n    LanguageEn.language,\n  )"),
        has("val sites: List[SiteLanguage] = List(\n    LanguageEn.site,\n  )"),
      )
    )
  }

  private def sourceOf(first: List[Section], second: List[Section]): String = LanguagesSource.of(
    NonEmptyList.of(english.copy(site = first.some), english.copy(code = "fr", site = second.some))
  )

  /** How often the source has a part. */
  private def countOf(source: String, part: String): Int =
    java.util.regex.Pattern.quote(part).r.findAllIn(source).length

  def libraries: Result = {
    val form           = Section("form", List(NamedText("title", "Send")))
    val texts          = Section("libraries", List(NamedText("cats", "Types")))
    val English        = "libraries = LanguageEn.site.texts.libraries,"
    val EnglishIsUsed  = "librariesLanguage = LanguageEn.language,"
    val OwnIsUsed      = "librariesLanguage = language,"
    val withoutLibrary = sourceOf(List(form, texts), List(form))
    val withLibrary    = sourceOf(List(form, texts), List(form, texts))
    Result.all(
      List(
        List(English, EnglishIsUsed, OwnIsUsed).map(countOf(withoutLibrary, _)) ==== List(1, 1, 1),
        List(English, EnglishIsUsed, OwnIsUsed).map(countOf(withLibrary, _)) ==== List(0, 0, 2),
      )
    )
  }

  def signatureExample: Result = {
    val title  = NamedText("title", "Send")
    val source = sourceOf(
      List(Section("form", List(title, NamedText("fromHintExample", "Love, Noah")))),
      List(Section("form", List(title))),
    )
    List("fromHintExample = \"Love, Noah\".some,", "fromHintExample = none[String],").map(countOf(source, _)) ====
      List(1, 1)
  }

  def spacing: Result = Result.all(
    List("en" -> "Spaced", "ko" -> "Spaced", "ja" -> "Joined", "zh-Hant-TW" -> "Joined").map {
      case (code, expected) =>
        val source = LanguagesSource.of(NonEmptyList.of(english.copy(code = code)))
        (code -> "spacing = WordSpacing\\.\\w+,".r.findAllIn(source).toList) ====
          (code -> List(s"spacing = WordSpacing.$expected,"))
    }
  )

  def names: Result =
    List("en", "pt-BR", "zh-Hant-HK", "es-419").map(LanguagesSource.objectName) ====
      List("LanguageEn", "LanguagePtBr", "LanguageZhHantHk", "LanguageEs419")

  def literals: Result = LanguagesSource.literal("a \"b\" \\ 한 $x") ==== "\"a \\\"b\\\" \\\\ 한 $x\""

  def generates: Result = {
    val folder = Files.createTempDirectory("languages")
    val target = folder.resolve("made").resolve("Languages.scala")
    val _      = Files.writeString(folder.resolve("ko.json"), "[]")
    val _      = Files.writeString(folder.resolve("notes.txt"), "not a language")
    val wrong  = GenerateLanguages.generate(folder, target)
    val before = Files.exists(target)
    val _      = Files.delete(folder.resolve("ko.json"))
    val _      = Files.writeString(
      folder.resolve("en.json"),
      """{ "format": 1, "code": "en", "englishName": "English", "nativeName": "English", "message": { "greetings": [{ "id": "name", "text": "{name}" }] },
        | "places": {}, "calendar": {}, "buttons": {}, "site": {} }""".stripMargin,
    )
    val right  = GenerateLanguages.generate(folder, target)
    Result.all(
      List(
        wrong ==== Left("The language files are not valid:\n  ko.json: is not an object"),
        before ==== false,
        right ==== Right(()),
        Result.assert(Files.readString(target).contains("private object LanguageEn {")),
      )
    )
  }
}
