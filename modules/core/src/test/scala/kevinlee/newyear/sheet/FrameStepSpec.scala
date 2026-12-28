package kevinlee.newyear.sheet

import hedgehog.*
import hedgehog.runner.*

object FrameStepSpec extends Properties {

  override def tests: List[Test] = List(
    property("a frame in time moves the card by its own time", inTime),
    property("a long break moves the card only a bit", longBreak),
    example("a frame never moves the card back", neverBack),
  )

  def inTime: Property =
    for {
      last  <- Gen.double(Range.linearFrac(0.0, 100000.0)).log("last")
      break <- Gen.double(Range.linearFrac(0.0, 99.0)).log("break")
    } yield Result.assert(math.abs(FrameStep.between(last, last + break) - break / 1000.0) < 1e-6)

  def longBreak: Property =
    for {
      last  <- Gen.double(Range.linearFrac(0.0, 100000.0)).log("last")
      break <- Gen.double(Range.linearFrac(101.0, 1000000.0)).log("break")
    } yield FrameStep.between(last, last + break) ==== FrameStep.Longest

  def neverBack: Result = FrameStep.between(20.0, 10.0) ==== 0.0
}
