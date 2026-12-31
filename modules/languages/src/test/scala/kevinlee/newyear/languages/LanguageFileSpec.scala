package kevinlee.newyear.languages

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object LanguageFileSpec extends Properties {

  override def tests: List[Test] = List(
    example("English is first, and the others are in the order of their English names", order),
    example("a language with no texts of the site is only for messages", messageOnly),
    example("the notes for the translator are not in the result", ignoresNotes),
    example("a wrong file gives the place and the problem of each error", errors),
    example("an error in one file does not hide the errors of the others", allFiles),
    example("the English file must be there with the texts of the site", needsEnglish),
    example("the parts of the card have the same texts as in English", parts),
    example("the lines for a phone have the same words", sameWords),
    example("a new line is in the place of a space, but not in a language with no spaces between the words", newLines),
    example("a language with no spaces between the words can have a space before a new line, and not after it", spaces),
    example("each language needs its texts for the buttons", buttons),
    example(
      "the texts about the libraries can be only in English, and no other part of the site",
      onlyEnglishLibraries
    ),
    example("only a language that shows the sender as typed has the example of a signature", signatureExample),
  )

  private val greetings: String =
    """[{ "id": "dear", "text": "Dear {name},", "use": "note" }, { "id": "name", "text": "{name}," }]"""

  private val message: String =
    s"""{ "greetings": $greetings, "wish": "Be|warm.", "wishTall": "Be|warm.", "signature": "{sender}" }"""

  private val rest: String =
    """"places": { "seoul": "Seoul" }, "calendar": { "january": "January {year}" }, "buttons": { "skip": "Skip" }"""

  private val site: String = """{ "form": { "title": "Send", "ready": "For {name}" } }"""

  private def content(code: String, message: String, rest: String, more: String): String =
    s"""{ "format": 1, "code": "$code", "englishName": "x", "nativeName": "X", "message": $message, $rest$more }"""

  private val english: (String, String) = "en.json" -> content("en", message, rest, s""", "site": $site""")

  private def problems(files: (String, String)*): List[String] =
    LanguageFile.readAll(files.toList).fold(_.toList.map(LanguageError.message), _ => Nil)

  /** The errors of a file `ko.json` next to a correct English file. `wishTall` has the same text as `wish`, so it has the same
    * errors, and they are not here.
    */
  private def korean(content: String): List[String] =
    problems(english, "ko.json" -> content).filterNot(problem =>
      problem.contains("message.wishTall") && !problem.contains("same words")
    )

  def order: Result = {
    val names =
      List(
        "ko" -> "Korean",
        "de" -> "German",
        "tr" -> "Turkish",
        "hr" -> "Croatian",
        "cs" -> "Czech",
        "sq" -> "Albanian"
      )
    val files = names.map {
      case (code, name) => (code + ".json") -> content(code, message, rest, "").replace("\"x\"", "\"" + name + "\"")
    }
    LanguageFile.readAll(files :+ english).map(_.toList.map(_.code)).toOption ====
      List("en", "sq", "hr", "cs", "de", "ko", "tr").some
  }

  def messageOnly: Result =
    LanguageFile
      .readAll(List(english, "ko.json" -> content("ko", message, rest, "")))
      .map(_.toList.map(language => language.code -> language.site.isDefined))
      .toOption ==== List("en" -> true, "ko" -> false).some

  def ignoresNotes: Result = {
    val notes = s""", "site": $site, "backTranslation": {}, "confidence": "low", "notes": "Check | this.""""
    LanguageFile.readAll(List("en.json" -> content("en", message, rest, notes))).toOption ====
      LanguageFile.readAll(List(english)).toOption
  }

  def errors: Result = {
    def withGreetings(items: String): String =
      content("ko", s"""{ "greetings": $items, "wish": "w", "wishTall": "w", "signature": "{sender}" }""", rest, "")
    def withWish(wish: String): String       =
      content(
        "ko",
        s"""{ "greetings": $greetings, "wish": $wish, "wishTall": $wish, "signature": "{sender}" }""",
        rest,
        ""
      )
    def withSite(site: String): String       = content("ko", message, rest, s""", "site": $site""")
    Result.all(
      List(
        korean(content("ko", message, rest, "")) ==== Nil,
        Result.assert(korean("{").exists(_.startsWith("ko.json: is not valid JSON"))),
        korean("[]") ==== List("ko.json: is not an object"),
        korean(content("ja", message, rest, "")) ==== List("ko.json: code is not the name of the file"),
        problems(english, "KO.json" -> content("KO", message, rest, "")) ====
          List("KO.json: code is not a language code, for example ko or zh-Hant-TW"),
        korean(content("ko", message, rest, "").replace("\"format\": 1", "\"format\": 2")) ====
          List("ko.json: format is not 1"),
        korean(content("ko", message, rest, """, "sites": {}""")) ====
          List("ko.json: sites is not a field of the format"),
        // The search of the site needs the English name.
        korean(content("ko", message, rest, "").replace(""" "englishName": "x",""", "")) ====
          List("ko.json: englishName is missing"),
        // the texts
        korean(withWish("\"\"")) ==== List("ko.json: message.wish is empty"),
        korean(withWish("1")) ==== List("ko.json: message.wish is not a text"),
        korean(withWish("\" w\"")) ==== List("ko.json: message.wish has a space at its start or its end"),
        korean(withWish("\"a\\nb\"")) ==== List("ko.json: message.wish has a line break or a hidden character"),
        korean(withWish("\"a|b|c\"")) ==== Nil,
        List("|a", "a|", "a||b", "a| b", "a |b").map(wish => korean(withWish("\"" + wish + "\""))) ====
          List.fill(5)(
            List("ko.json: message.wish has a | at its start or its end, or next to a space or to another |")
          ),
        korean(withGreetings("""[{ "id": "name", "text": "{name}|," }]""")) ====
          List("ko.json: message.greetings[0].text cannot have a |"),
        korean(withWish("\"a {b\"")) ====
          List("ko.json: message.wish has a { or a } that is not part of a placeholder"),
        korean(withWish("\"{name}\"")) ==== List("ko.json: message.wish must have no placeholder"),
        // the greetings
        korean(withGreetings("""[{ "id": "to", "text": "To {name}" }]""")) ====
          List("ko.json: message.greetings must end with the id \"name\""),
        korean(withGreetings("""[{ "id": "name", "text": "{name}" }, { "id": "name", "text": "{name}" }]""")) ====
          List("ko.json: message.greetings has the same id more than once"),
        korean(withGreetings("[]")) ==== List("ko.json: message.greetings must end with the id \"name\""),
        korean(
          withGreetings("""[{ "id": "A b", "text": "Hi" }, { "id": "name", "text": "{name}{name}" }]""")
        ) ==== List(
          "ko.json: message.greetings[0].id can have only lower-case letters, digits and -",
          "ko.json: message.greetings[0].text must have {name} once, and no other placeholder",
          "ko.json: message.greetings[1].text must have {name} once, and no other placeholder",
        ),
        // the same texts as in English
        korean(withSite("""{ "form": { "title": "T" } }""")) ==== List("ko.json: site.form.ready is missing"),
        korean(withSite("""{ "form": { "title": "T", "ready": "For {title}" } }""")) ====
          List("ko.json: site.form.ready must have {name} once, and no other placeholder"),
        korean(withSite("""{ "form": { "title": "T", "ready": "{name}", "more": "M" } }""")) ====
          List("ko.json: site.form.more is not a text of en.json"),
        korean(withSite("{}")) ==== List("ko.json: site.form is missing"),
      )
    )
  }

  /** The errors of `ko.json` with this signature and this part `site`, next to an English file with 2 parts. */
  private def koreanSite(signature: String, site: String): List[String] = {
    def file(code: String, signature: String, site: String): (String, String) =
      s"$code.json" -> content(code, message.replace("{sender}", signature), rest, s""", "site": $site""")
    problems(
      file(
        "en",
        "{sender}",
        """{ "form": { "hint": "Name", "fromHintExample": "Love, Noah" }, "libraries": { "cats": "Types" } }""",
      ),
      file("ko", signature, site),
    )
  }

  private val ownExample: String = """"fromHintExample": "Noah""""

  def onlyEnglishLibraries: Result = Result.all(
    List(
      koreanSite("{sender}", s"""{ "form": { "hint": "H", $ownExample } }""") ==== Nil,
      koreanSite("{sender}", s"""{ "form": { "hint": "H", $ownExample }, "libraries": { "cats": "T" } }""") ==== Nil,
      koreanSite("{sender}", s"""{ "form": { "hint": "H", $ownExample }, "libraries": {} }""") ====
        List("ko.json: site.libraries.cats is missing"),
      koreanSite("{sender}", """{ "libraries": { "cats": "T" } }""") ==== List("ko.json: site.form is missing"),
    )
  )

  /** In the other languages, the card adds the closing words, so an example with such words would be wrong. */
  def signatureExample: Result = Result.all(
    List(
      koreanSite("{sender}", """{ "form": { "hint": "H" } }""") ====
        List("ko.json: site.form.fromHintExample is missing"),
      koreanSite("From {sender}", """{ "form": { "hint": "H" } }""") ==== Nil,
      koreanSite("From {sender}", s"""{ "form": { "hint": "H", $ownExample } }""") ====
        List("ko.json: site.form.fromHintExample is only for a language whose signature is {sender}"),
    )
  )

  def allFiles: Result =
    problems(english, "ko.json" -> "[]", "ja.json" -> "[]") ====
      List("ko.json: is not an object", "ja.json: is not an object")

  def needsEnglish: Result = Result.all(
    List(
      problems("ko.json" -> content("ko", message, rest, "")) ==== List("en.json: site is missing"),
      problems("en.json" -> content("en", message, rest, "")) ==== List("en.json: site is missing"),
    )
  )

  def parts: Result = Result.all(
    List(
      korean(content("ko", message, rest.replace("\"Seoul\"", "\"\""), "")) ==== List("ko.json: places.seoul is empty"),
      korean(content("ko", message, rest.replace("seoul", "busan"), "")) ====
        List("ko.json: places.seoul is missing", "ko.json: places.busan is not a text of en.json"),
      korean(content("ko", message, rest.replace("{year}", "2027"), "")) ====
        List("ko.json: calendar.january must have {year} once, and no other placeholder"),
    )
  )

  def sameWords: Result =
    korean(content("ko", message.replace("\"wishTall\": \"Be|warm.\"", "\"wishTall\": \"Be|cold.\""), rest, "")) ====
      List("ko.json: message.wishTall does not have the same words as message.wish")

  /** A language file with this wish. */
  private def withWish(code: String, wish: String, wishTall: String): (String, String) = {
    val texts =
      s"""{ "greetings": $greetings, "wish": "$wish", "wishTall": "$wishTall", "signature": "{sender}" }"""
    s"$code.json" -> content(code, texts, rest, "")
  }

  /** The wish in the result, or the errors. */
  private def wishOf(code: String, wish: String, wishTall: String): Either[List[String], List[String]] =
    LanguageFile
      .readAll(List(english, withWish(code, wish, wishTall)))
      .toEither
      .bimap(
        _.toList.map(LanguageError.message),
        _.toList.filter(_.code === code).flatMap(_.message).filter(_.name.startsWith("wish")).map(_.text),
      )

  def newLines: Result = Result.all(
    List(
      wishOf("ko", "a|b c", "a|b|c") ==== Right(List("a |b c", "a |b |c")),
      wishOf("ja", "今日が|明日へ", "今|日が|明日へ") ==== Right(List("今日が|明日へ", "今|日が|明日へ")),
      wishOf("ko", "今日が|明日へ", "今|日が|明日へ") ====
        Left(List("ko.json: message.wishTall does not have the same words as message.wish")),
      // The first part of the code tells the language.
      Result.all(
        List("zh-Hans", "zh-Hant-TW", "yue-Hant-HK", "nan-Hant-TW", "th", "lo", "km", "my").map(code =>
          (wishOf(code, "a|b", "ab") ==== Right(List("a|b", "ab"))).log(code)
        )
      ),
    )
  )

  def spaces: Result = {
    val problem = "has a | at its start or its end, or next to a space or to another |"
    Result.all(
      List(
        wishOf("th", "วันนี้ |และ", "วัน|นี้ |และ") ==== Right(List("วันนี้ |และ", "วัน|นี้ |และ")),
        // The space is a part of the text, so both texts need it.
        wishOf("th", "วันนี้ |และ", "วันนี้|และ") ====
          Left(List("th.json: message.wishTall does not have the same words as message.wish")),
      ) ++ List("a| b", "a | b", "|a", "a|", "a||b", "a| |b").map(wish =>
        wishOf("th", wish, "ab") ==== Left(List("th.json: message.wish " + problem))
      )
    )
  }

  def buttons: Result = Result.all(
    List(
      korean(content("ko", message, rest.replace("skip", "tap"), "")) ====
        List("ko.json: buttons.skip is missing", "ko.json: buttons.tap is not a text of en.json"),
      korean(content("ko", message, rest.replace("\"buttons\"", "\"button\""), "")) ====
        List("ko.json: button is not a field of the format", "ko.json: buttons is missing"),
    )
  )
}
