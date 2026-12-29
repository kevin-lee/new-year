package kevinlee.newyear.paint

import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.paint.Canvas2d.*

import scala.scalajs.js

object Canvas2dSpec extends Properties {

  override def tests: List[Test] = List(
    property("a box with round corners goes once around its 4 corners, also with a radius that is too large", roundBox),
    example("a canvas that nobody needs any more has no pixels", release),
  )

  /** The calls of the path, on a canvas that has only the functions of old browsers. */
  private def pathOf(draw: Canvas2d => Unit): List[(String, List[Double])] = {
    val calls                             = js.Array[(String, List[Double])]()
    def record(name: String): js.Function = {
      val call: js.ThisFunction1[js.Any, js.Array[Double], Unit] = (_, numbers) => {
        val _ = calls.push(name -> numbers.toList)
      }
      // Gives all the arguments of the call as 1 array.
      new js.Function("f", "return function (...a) { f.call(this, a); };")
        .asInstanceOf[js.Function1[js.Any, js.Function]](call) // scalafix:ok DisableSyntax.asInstanceOf
    }
    draw(
      js.Dynamic
        .literal(moveTo = record("moveTo"), arcTo = record("arcTo"), closePath = record("closePath"))
        .asInstanceOf[Canvas2d] // scalafix:ok DisableSyntax.asInstanceOf
    )
    calls.toList
  }

  private val genSize: Gen[Double] = Gen.double(Range.linearFrac(1.0, 500.0))

  def roundBox: Property =
    for {
      x <- Gen.double(Range.linearFrac(-500.0, 500.0)).log("x")
      y <- Gen.double(Range.linearFrac(-500.0, 500.0)).log("y")
      w <- genSize.log("w")
      h <- genSize.log("h")
      r <- genSize.log("r")
    } yield {
      val corner = math.min(r, math.min(w, h) / 2.0)
      pathOf(_.roundBox(x, y, w, h, r)) ==== List(
        "moveTo"    -> List(x + corner, y),
        "arcTo"     -> List(x + w, y, x + w, y + h, corner),
        "arcTo"     -> List(x + w, y + h, x, y + h, corner),
        "arcTo"     -> List(x, y + h, x, y, corner),
        "arcTo"     -> List(x, y, x + w, y, corner),
        "closePath" -> Nil,
      )
    }

  def release: Result = {
    val canvas = js.Dynamic.literal(width = 780, height = 256)
    js.Dynamic.literal(canvas = canvas).asInstanceOf[Canvas2d].release() // scalafix:ok DisableSyntax.asInstanceOf
    Result.all(
      List(
        canvas.width.asInstanceOf[Int] ==== 0, // scalafix:ok DisableSyntax.asInstanceOf
        canvas.height.asInstanceOf[Int] ==== 0, // scalafix:ok DisableSyntax.asInstanceOf
      )
    )
  }
}
