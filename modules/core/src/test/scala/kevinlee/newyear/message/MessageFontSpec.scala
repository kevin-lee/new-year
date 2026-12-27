package kevinlee.newyear.message

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.i18n.{Language, Languages}
import kevinlee.newyear.model.PersonName

object MessageFontSpec extends Properties {

  override def tests: List[Test] = List(
    example("the marker font stays for the letters that it has, and for scripts with their own font", marker),
    example("one letter that the marker font does not have changes the font", playful),
    example("a message in English or Korean keeps the marker font and loads no large font", keeps),
    example("a name can change the font of the whole message", names),
    example("Japanese, China, and Taiwan and Hong Kong each have their font for Chinese characters", han),
    example("a Japanese or Chinese name in another language gets a font too", hanNames),
    example("the scripts with joined letters and from right to left have their fonts", joined),
    example("a text loads only the fonts of its scripts", loads),
    example("the rare letters of Armenian, Khmer and Burmese have the font of their script", rareLetters),
    example("the font of the alphabet is the first one, then the one for Chinese characters", stacks),
  )

  private val english: Language = Languages.English.language

  private def alphabets(texts: String*): List[AlphabetFont] =
    texts.toList.map(MessageFont.of(english, _).alphabet)

  /** The font of a message with these names. A code of a language that has no file yet gets the English texts. */
  private def fontOf(code: String, names: String*): Option[MessageFont] =
    MessageFont
      .of(Language.parse(code).getOrElse(english.copy(code = code)), names.toList.map(PersonName.unsafeFrom))
      .some

  def marker: Result =
    alphabets(
      "Merry Christmas",
      "Zoë Ñandú ß ÿ",
      "Œuvre ı",
      "“Emma” – …",
      "케빈 🎄",
      "შობა",
      "Ծնունդ",
      "ถึง",
      "さくら",
      ""
    ) ====
      List.fill(10)(AlphabetFont.Marker)

  def playful: Result = alphabets("Łukasz", "Győző", "Иван", "Ελένη", "Nguyễn", "Yoʻldosh", "Emma Š") ====
    List.fill(7)(AlphabetFont.Playful)

  def keeps: Result = List("en", "ko").map(fontOf(_, "Zoë 지우")) ==== List.fill(2)(MessageFont.Default.some)

  def names: Result = Result.all(
    List(
      fontOf("en", "Kevin", "Łukasz") ==== MessageFont(AlphabetFont.Playful, none).some,
      fontOf("en") ==== MessageFont.Default.some,
    )
  )

  def han: Result =
    List("ja", "zh-Hans", "zh-Hant-TW", "zh-Hant-HK", "yue-Hant-HK", "nan-Hant-TW", "ko")
      .map(fontOf(_, "王小明").flatMap(_.han)) ====
      (List(HanFont.Japanese, HanFont.Simplified) ++ List.fill(5)(HanFont.Traditional)).map(_.some)

  def hanNames: Result = Result.all(
    List(
      List("さくら", "王小明", "桜さくら", "Emma", "지우").map(fontOf("en", _).flatMap(_.han)) ====
        List(HanFont.Japanese.some, HanFont.Traditional.some, HanFont.Japanese.some, none, none),
      // The language of the message decides, not the name.
      fontOf("zh-Hans", "さくら").flatMap(_.han) ==== HanFont.Simplified.some,
      fontOf("ja", "王小明").flatMap(_.han) ==== HanFont.Japanese.some,
      fontOf("ja", "Łukasz さくら") ==== MessageFont(AlphabetFont.Playful, HanFont.Japanese.some).some,
    )
  )

  def joined: Result = {
    def load(name: String): List[String] =
      MessageFont.of(english, List(PersonName.unsafeFrom(name))).familiesFor(name).drop(1).sorted
    Result.all(
      List(
        "नेहा" -> List("Playpen Sans Deva"),
        "নেহা" -> List("Noto Serif Bengali"),
        "ਨੇਹਾ" -> List("Noto Serif Gurmukhi"),
        "நேகா" -> List("Kavivanar"),
        "నేహా" -> List("Lakki Reddy"),
        "ನೇಹಾ" -> List("Noto Serif Kannada"),
        "നേഹ"  -> List("Chilanka"),
        "નેહા" -> List("Noto Serif Gujarati"),
        "නේහා" -> List("Noto Serif Sinhala"),
        "محمد" -> List("Playpen Sans Arabic"),
        "דנה"  -> List("Playpen Sans Hebrew"),
      ).map { case (name, fonts) => (name -> load(name)) ==== (name -> fonts) }
    )
  }

  def loads: Result = Result.all(
    List(
      MessageFont.Default.familiesFor("Merry Christmas, Emma!") ==== List("Gochi Hand"),
      MessageFont.Default.familiesFor("메리 크리스마스") ==== List("Gochi Hand", "Gaegu"),
      List("ถึง", "შობა", "Ծնունդ", "ເຖິງ", "ជូន", "သို့").map(MessageFont.Default.familiesFor(_).drop(1)) ====
        List(
          List("Playpen Sans Thai"),
          List("Noto Serif Georgian"),
          List("Noto Serif Armenian"),
          List("Noto Serif Lao"),
          List("Noto Serif Khmer"),
          List("Padauk"),
        ),
      MessageFont(AlphabetFont.Marker, HanFont.Japanese.some).familiesFor("メリー 지우") ====
        List("Gochi Hand", "Klee One", "LXGW WenKai TC", "Gaegu"),
    )
  )

  def rareLetters: Result = Result.all(
    List(
      "\ufb13\ufb17" -> "Noto Serif Armenian",
      "\u19e0\u19ff" -> "Noto Serif Khmer",
      "\ua92e"       -> "Padauk",
      "\ua9e0\ua9fe" -> "Padauk",
      "\uaa60\uaa7f" -> "Padauk",
    ).map { case (text, family) => MessageFont.Default.familiesFor(text) ==== List("Gochi Hand", family) }
  )

  def stacks: Result = Result.all(
    List(
      MessageFont.Default.families.take(2) ==== List("Gochi Hand", "Gaegu"),
      MessageFont(AlphabetFont.Playful, none).families.take(2) ==== List("Playpen Sans", "Gaegu"),
      MessageFont(AlphabetFont.Marker, HanFont.Japanese.some).families.take(2) ==== List("Gochi Hand", "Klee One"),
      MessageFont(AlphabetFont.Marker, HanFont.Traditional.some).families.take(2) ====
        List("Gochi Hand", "LXGW WenKai TC"),
      MessageFont(AlphabetFont.Marker, HanFont.Simplified.some).families.take(3) ====
        List("Gochi Hand", "Klee Marks", "LXGW WenKai TC"),
      Result.assert(MessageFont.Default.stack.startsWith("'Gochi Hand', 'Gaegu', ")),
      Result.assert(MessageFont.Default.stack.endsWith(", cursive")),
    )
  )
}
