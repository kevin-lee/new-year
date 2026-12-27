package kevinlee.newyear.sheet

import hedgehog.*
import hedgehog.runner.*

object PaceSpec extends Properties {

  override def tests: List[Test] = List(
    property("a device that is fast enough keeps the sharp picture", fast),
    example("a phone that saves its battery draws 30 frames in a second, and that is not slow", saving),
    example("a slow device gets a less sharp picture, but not less than the lowest", slow),
    example("some late frames are not a slow device", some),
  )

  private def after(steps: List[Double]): Pace = steps.foldLeft(Pace.Start)(_.next(_))

  def fast: Property =
    for {
      steps <- Gen.double(Range.linearFrac(0.004, 0.034)).list(Range.linear(0, 300)).log("steps")
    } yield after(steps).share ==== 1.0

  def saving: Result = after(List.fill(600)(1.0 / 30.0)).share ==== 1.0

  def slow: Result = Result.all(
    List(
      Result.assert(after(List.fill(Pace.Watched)(0.07)).share < 1.0),
      after(List.fill(2000)(0.07)).share ==== Pace.Lowest,
    )
  )

  def some: Result =
    after(List.tabulate(600)(i => if (i % 4 == 0) 0.09 else 0.016)).share ==== 1.0
}
