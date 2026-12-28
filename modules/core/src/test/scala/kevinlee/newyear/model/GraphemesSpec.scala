package kevinlee.newyear.model

import hedgehog.*
import hedgehog.runner.*

object GraphemesSpec extends Properties {

  override def tests: List[Test] = List(
    example("a letter below another letter stays with it in Khmer and Burmese", stacked),
    example("the vowels and the tones of Thai and Lao stay with their letter", signs),
    example("the characters of Japanese and Chinese are each alone", alone),
    example("an emoji of several parts and a flag are 1 character", emoji),
    example("a joiner stays with the letter before it, and joins the next one only where a script needs it", joiner),
    example("a digit and the key around it are 1 character", keycap),
  )

  def stacked: Result = Result.all(
    List(
      Graphemes.split("បុណ្យ") ==== List("បុ", "ណ្យ"),
      Graphemes.split("ខ្មែរ") ==== List("ខ្មែ", "រ"),
      Graphemes.split("ခရစ္စမတ်") ==== List("ခ", "ရ", "စ္စ", "မ", "တ်"),
    )
  )

  def signs: Result = Result.all(
    List(
      Graphemes.split("สุขสันต์") ==== List("สุ", "ข", "สั", "น", "ต์"),
      Graphemes.split("น้ำ") ==== List("น้ำ"),
      Graphemes.split("ນ້ຳ") ==== List("ນ້ຳ"),
    )
  )

  def alone: Result = Graphemes.split("聖誕快樂！メリー") ==== List("聖", "誕", "快", "樂", "！", "メ", "リ", "ー")

  def emoji: Result = Graphemes.split("👩‍👩‍👧🇰🇷👍🏽") ==== List("👩‍👩‍👧", "🇰🇷", "👍🏽")

  def joiner: Result = Result.all(
    List(
      Graphemes.split("a\u200Db\u200D\u200Dc") ==== List("a\u200D", "b\u200D\u200D", "c"),
      Graphemes.split("e\u0301\u200Db") ==== List("e\u0301\u200D", "b"),
      Graphemes.split("a\u200D b") ==== List("a\u200D", " ", "b"),
      Graphemes.split("ه\u200Dم") ==== List("ه\u200D", "م"),
      Graphemes.split("a\u200D👧") ==== List("a\u200D", "👧"),
      Graphemes.split("👧\u200Da") ==== List("👧\u200D", "a"),
      // Sinhala and Hindi letters that make 1 shape
      Graphemes.split("ශ්\u200Dරී") ==== List("ශ්\u200Dරී"),
      Graphemes.split("क्\u200Dष") ==== List("क्\u200Dष"),
      // An emoji of 2024 (U+1FADF), which Java 21 does not know
      Graphemes.split("👩\u200D\uD83E\uDEDF") ==== List("👩\u200D\uD83E\uDEDF"),
      // Emoji whose last part is a sign, a heart, an arrow of mathematics, or after a skin color
      Graphemes
        .split("🏃🏽‍♀️‍➡️🏳️‍🌈❤️‍🔥🙂‍↔️👩🏽‍🚀") ==== List("🏃🏽‍♀️‍➡️", "🏳️‍🌈", "❤️‍🔥", "🙂‍↔️", "👩🏽‍🚀"),
    )
  )

  // The key is the enclosing mark U+20E3.
  def keycap: Result = Graphemes.split("1\uFE0F\u20E32\u20E3") ==== List("1\uFE0F\u20E3", "2\u20E3")
}
