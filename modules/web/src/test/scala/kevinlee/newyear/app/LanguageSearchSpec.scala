package kevinlee.newyear.app

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.i18n.{Language, Languages, SiteLanguage}

object LanguageSearchSpec extends Properties {

  override def tests: List[Test] = List(
    example("with nothing typed, the search gives all languages in their order", all),
    property("each language is in the results for each of its names and its code", ownNames),
    example("a part of the native name, the English name or the code finds a language", parts),
    example("upper case, accents and the sign in Oʻzbek do not matter", plain),
    example("the languages with joined letters or from right to left are found by their names", newScripts),
    example("each typed word must fit, in any order", words),
    example("the languages that fit best are first", ranks),
    example("the Korean site also finds the Korean names", korean),
    example("a Korean name fits after each key of the keyboard", koreanKeys),
    example("a search with no result is empty", nothing),
    example("the mark starts at the language of now, and goes to the first result", marks),
    example("the mark moves in the results, and from the last one to the first one", moves),
  )

  /** Languages for the search, with names in different scripts. Each one is its code, its English name, its own name and its
    * Korean name.
    */
  private val samples: List[(Language, String)] = List(
    ("az", "Azerbaijani", "Azərbaycan", "아제르바이잔어"),
    ("nl", "Dutch", "Nederlands", "네덜란드어"),
    ("en", "English", "English", "영어"),
    ("et", "Estonian", "Eesti", "에스토니아어"),
    ("ka", "Georgian", "ქართული", "조지아어"),
    ("gu", "Gujarati", "ગુજરાતી", "구자라트어"),
    ("he", "Hebrew", "עברית", "히브리어"),
    ("hi", "Hindi", "हिन्दी", "힌디어"),
    ("ja", "Japanese", "日本語", "일본어"),
    ("ko", "Korean", "한국어", "한국어"),
    ("pt-BR", "Portuguese (Brazil)", "Português (Brasil)", "포르투갈어(브라질)"),
    ("ru", "Russian", "Русский", "러시아어"),
    ("tr", "Turkish", "Türkçe", "튀르키예어"),
    ("uz-Latn", "Uzbek", "Oʻzbek", "우즈베크어"),
    ("vi", "Vietnamese", "Tiếng Việt", "베트남어"),
  ).map {
    case (code, name, native, korean) =>
      (Languages.English.language.copy(code = code, englishName = name, nativeName = native), korean)
  }

  private val english: List[NamedLanguage] = samples.map {
    case (language, _) => NamedLanguage(language, language.englishName)
  }

  private val koreanNames: List[NamedLanguage] = samples.map { case (language, name) => NamedLanguage(language, name) }

  private def find(query: String): List[String] = LanguageSearch.find(english, query).map(_.language.code)

  private def findKorean(query: String): List[String] = LanguageSearch.find(koreanNames, query).map(_.language.code)

  def all: Result =
    List("", "  ", "-").map(find) ==== List.fill(3)(samples.map { case (language, _) => language.code })

  def newScripts: Result =
    List("हिन्दी", "हिन", "עברית", "ગુજ").map(find(_).headOption) ==== List("hi", "hi", "he", "gu").map(_.some)

  def ownNames: Property =
    for {
      named <- Gen.elementUnsafe(english ++ koreanNames).forAll
    } yield {
      val language = named.language
      val names    = List(language.nativeName, language.englishName, named.siteName, language.code)
      Result.all(
        names.map { name =>
          val found = LanguageSearch.find(List(named), name)
          (found ==== List(named)).log(name)
        }
      )
    }

  def parts: Result = Result.all(
    List(
      find("ქართ") ==== List("ka"),
      find("rgian") ==== List("ka"),
      find("georg") ==== List("ka"),
      find("日本") ==== List("ja"),
    )
  )

  def plain: Result = Result.all(
    List(
      find("turkce") ==== List("tr"),
      find("TÜRKÇE") ==== List("tr"),
      find("turkc" + "e" + 0x0327.toChar) ==== List("tr"),
      find("tieng viet") ==== List("vi"),
      find("azerbaycan") ==== List("az"),
      List("ozbek", "o'zbek", "o’zbek", "oʻzbek").map(find) ==== List.fill(4)(List("uz-Latn")),
      find("РУССКИЙ") ==== List("ru"),
    )
  )

  def words: Result = Result.all(
    List(
      find("portuguese brazil") ==== List("pt-BR"),
      find("brazil portuguese") ==== List("pt-BR"),
      find("portuguese japan") ==== Nil,
    )
  )

  def ranks: Result = Result.all(
    List(
      // "Azerbaijani" and "Gujarati" have "ja" too, and they are before Japanese in the list.
      find("ja") ==== List("ja", "az", "gu"),
      find("ko").headOption ==== "ko".some,
    )
  )

  def korean: Result = Result.all(
    List(
      findKorean("조지아어") ==== List("ka"),
      findKorean("조지아") ==== List("ka"),
      findKorean("georgian") ==== List("ka"),
      find("조지아") ==== Nil,
    )
  )

  /** What the field has after each key while the visitor types 조지아 with a Korean keyboard. */
  def koreanKeys: Result = Result.all(
    List("ㅈ", "조", "좆", "조지", "조징", "조지아").map(typed =>
      Result.assert(findKorean(typed).contains("ka")).log(typed + ": " + findKorean(typed).toString)
    ) ++ List(
      // 과 is typed as 고 and ㅏ, and 닭 ends with 2 letters.
      LanguageSearch.wordsOf("과") ==== List("ㄱㅗㅏ"),
      LanguageSearch.wordsOf("닭") ==== List("ㄷㅏㄹㄱ"),
      LanguageSearch.wordsOf("힣") ==== List("ㅎㅣㅎ"),
      LanguageSearch.wordsOf("가 각") ==== List("ㄱㅏ", "ㄱㅏㄱ"),
    )
  )

  def nothing: Result = List("xyz", "🎄 zzz").map(find) ==== List(Nil, Nil)

  private def code(picker: LanguagePicker): Option[String] = picker.marked.map(_.code)

  def marks: Result = SiteLanguage.parse("ko").map(_.language).fold(Result.failure) { current =>
    val start                                   = LanguagePicker.start(LanguageTarget.Message, current)
    def searched(query: String): LanguagePicker = start.searched(query, english, current)
    Result.all(
      List(
        start ==== LanguagePicker(LanguageTarget.Message, "", current.some, chosen = false),
        searched("turk") ==== LanguagePicker(
          LanguageTarget.Message,
          "turk",
          english.map(_.language).find(_.code === "tr"),
          chosen = false
        ),
        searched("xyz") ==== LanguagePicker(LanguageTarget.Message, "xyz", none, chosen = false),
        searched("turk").searched(" ", english, current) ==== LanguagePicker(
          LanguageTarget.Message,
          " ",
          current.some,
          chosen = false
        ),
      )
    )
  }

  def moves: Result = {
    val current = Languages.English.language
    val start   = LanguagePicker.start(LanguageTarget.Message, current)
    val first   = english.headOption.map(_.language.code)
    val last    = english.lastOption.map(_.language)
    val atEnd   = LanguagePicker(LanguageTarget.Message, "", last, chosen = false)
    val three   = start.searched("ja", english, current)
    val none    = start.searched("xyz", english, current)
    Result.all(
      List(
        code(start.moved(1, english)) ==== "et".some,
        code(start.moved(-1, english)) ==== "nl".some,
        code(atEnd.moved(1, english)) ==== first,
        atEnd.moved(1, english).moved(-1, english) ==== atEnd,
        List(1, 2, 3, 4).map(steps => code(three.moved(steps, english))) ====
          List("az".some, "gu".some, "ja".some, "az".some),
        none.moved(1, english) ==== none,
      )
    )
  }
}
