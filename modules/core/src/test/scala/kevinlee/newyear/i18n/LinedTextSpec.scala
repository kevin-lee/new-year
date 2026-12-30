package kevinlee.newyear.i18n

import hedgehog.*
import hedgehog.runner.*

object LinedTextSpec extends Properties {

  override def tests: List[Test] = List(
    example("a line starts at each mark, and has no space at its start or its end", lines),
    example("the text on 1 line has its spaces and no mark", plain),
    example("the pieces between the marks keep their spaces", pieces),
    property("the lines have all the letters of each message", allLetters),
  )

  /** English, Japanese with no spaces, and Thai with a space between the 2 parts of the sentence. */
  private val english: LinedText  = LinedText("May a healthy today lead |to a happy tomorrow")
  private val japanese: LinedText = LinedText("健やかな今日が|幸せな明日へ")
  private val thai: LinedText     = LinedText("ขอให้วันนี้|มีความสุข |และมีความหวัง")

  def lines: Result = Result.all(
    List(
      english.lines ==== List("May a healthy today lead", "to a happy tomorrow"),
      japanese.lines ==== List("健やかな今日が", "幸せな明日へ"),
      thai.lines ==== List("ขอให้วันนี้", "มีความสุข", "และมีความหวัง"),
      LinedText("1 line").lines ==== List("1 line"),
    )
  )

  def pieces: Result = Result.all(
    List(
      english.pieces ==== List("May a healthy today lead ", "to a happy tomorrow"),
      japanese.pieces ==== List("健やかな今日が", "幸せな明日へ"),
      thai.pieces ==== List("ขอให้วันนี้", "มีความสุข ", "และมีความหวัง"),
      LinedText("1 line").pieces ==== List("1 line"),
    )
  )

  def plain: Result = Result.all(
    List(
      english.plain ==== "May a healthy today lead to a happy tomorrow",
      japanese.plain ==== "健やかな今日が幸せな明日へ",
      thai.plain ==== "ขอให้วันนี้มีความสุข และมีความหวัง",
      LinedText("1 line").plain ==== "1 line",
    )
  )

  def allLetters: Property =
    for {
      language <- Gen.elementUnsafe(Languages.all).forAll
      message = language.message
    } yield Result.all(
      List(message.newYear, message.newYearTall, message.wish, message.wishTall).flatMap { text =>
        def letters(of: String): String = of.filterNot(_ == ' ')
        List(
          letters(text.lines.mkString) ==== letters(text.plain),
          text.lines.filter(line => line.isEmpty || line.trim != line) ==== Nil,
          Result.assert(!text.plain.contains('|')).log(text.plain),
        )
      }
    )
}
