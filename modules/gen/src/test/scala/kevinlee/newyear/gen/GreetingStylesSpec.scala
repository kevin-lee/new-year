package kevinlee.newyear.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

import java.nio.file.{Files, Paths}
import java.util.regex.Pattern

/** The greetings in the form often differ only at the end, for example `지우에게,` and `지우께,`. So the style sheet must
  * never hide a part of them, also with a long name.
  */
object GreetingStylesSpec extends Properties {

  override def tests: List[Test] = List(
    example("nothing hides the end of a greeting", nothingHidden),
    example("a greeting that is wider than the card goes on in the next line", wraps),
    example("a greeting has half of a row, or its own row when its text needs more", ownRow),
    example(
      "the titles and the inputs have the distance between the lines that the letters of the language need",
      lines
    ),
    example("a piece of a text with no spaces between the words stays on 1 line", pieces),
  )

  /** The style sheet with no comments. The tests run in the root folder of the repository. */
  private val css: String =
    Files.readString(Paths.get("static", "styles", "main.css")).replaceAll("(?s)/\\*.*?\\*/", "")

  /** The properties of the first rule with exactly this selector. It is empty when there is no such rule. */
  private def rule(selector: String): Map[String, String] =
    ("(?m)^" + Pattern.quote(selector) + raw"\s*\{([^}]*)\}")
      .r
      .findFirstMatchIn(css)
      .toList
      .flatMap(_.group(1).split(';').toList)
      .map(_.split(":", 2).toList.map(_.trim))
      .collect { case List(name, value) => name -> value }
      .toMap

  def nothingHidden: Result = {
    val text = rule(".greet label span")
    Result.all(
      List(
        // With a wrong selector, the other checks would pass.
        Result.assert(text.contains("font")).log(text.show),
        text.get("overflow") ==== none[String],
        text.get("text-overflow") ==== none[String],
        text.get("white-space") ==== none[String],
      )
    )
  }

  /** A name can be 1 long word, so the line can break inside of a word too. */
  def wraps: Result = rule(".greet label span").get("overflow-wrap") ==== "anywhere".some

  def ownRow: Result = {
    val row    = rule(".greet")
    val option = rule(".greet label")
    Result.all(
      List(
        row.get("display") ==== "flex".some,
        row.get("flex-wrap") ==== "wrap".some,
        option.get("flex") ==== "0 1 calc(50% - 4px)".some,
        option.get("min-width") ==== "fit-content".some,
        // The 2 halves and the gap between them fill the row.
        row.get("gap") ==== "8px".some,
      )
    )
  }

  /** Many scripts have marks above and below the letters, so the page has values for the language of the site. */
  def lines: Result = Result.all(
    List(
      rule(".card h1").get("font").exists(_.contains("var(--title-lines)")) ==== true,
      rule(".field input[type=\"text\"]").get("font").exists(_.contains("var(--input-lines)")) ==== true,
      rule(":root").get("--title-lines") ==== "1.25".some,
      rule(":root").get("--input-lines") ==== "1.4".some,
    )
  )

  /** The form and the letter have such pieces, for example `あけまして` in Japanese. A piece that is wider than its place can still
    * break, so `white-space: nowrap` is wrong here.
    */
  def pieces: Result = Result.all(
    List(
      rule(".piece").get("display") ==== "inline-block".some,
      rule(".piece").get("white-space") ==== none[String],
    )
  )
}
