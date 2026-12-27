package kevinlee.newyear.card

import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.card.Color.hex

object ColorSpec extends Properties {

  override def tests: List[Test] = List(
    example("mix", mixes),
    example("ramp goes through all its colors", ramps),
    property("a mix is always a color", valid),
    example("a color with an opacity", alpha),
  )

  def mixes: Result = Result.all(
    List(
      Color.mix(hex("#000000"), hex("#ffffff"), 0.0).css ==== "#000000",
      Color.mix(hex("#000000"), hex("#ffffff"), 1.0).css ==== "#ffffff",
      Color.mix(hex("#000000"), hex("#ffffff"), 0.5).css ==== "#808080",
      Color.mix(hex("#0a0b0c"), hex("#ffffff"), -3.0).css ==== "#0a0b0c",
    )
  )

  def ramps: Result = {
    val stops = Vector(hex("#000000"), hex("#ff0000"), hex("#ffff00"))
    List(0.0, 0.25, 0.5, 0.75, 1.0, 2.0).map(Color.ramp(stops, _).css) ====
      List("#000000", "#800000", "#ff0000", "#ff8000", "#ffff00", "#ffff00")
  }

  def valid: Property =
    for {
      k <- Gen.double(Range.linearFracFrom(0.0, -2.0, 3.0)).forAll
      mixed = Color.mix(hex("#0f8a03"), hex("#ff0110"), k).css
    } yield Result.assert(mixed.matches("#[0-9a-f]{6}")).log(mixed)

  def alpha: Result = hex("#ff8a24").alpha(0.5) ==== "rgba(255,138,36,0.5)"
}
