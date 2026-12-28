package kevinlee.newyear.site

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object DebugOptionSpec extends Properties {

  override def tests: List[Test] = List(
    example("?debug=text asks for the letter, also next to other parts of the query", text),
    example("each other query has no debug option", others),
  )

  def text: Result = Result.all(
    List("?debug=text", "?a=b&debug=text", "?debug=text&a=b").map(DebugOption.parse(_) ==== DebugOption.Text.some)
  )

  def others: Result = Result.all(
    List("", "?", "?debug", "?debug=", "?debug=other", "?debug=texts", "?nodebug=text", "?text")
      .map(DebugOption.parse(_) ==== none[DebugOption])
  )
}
