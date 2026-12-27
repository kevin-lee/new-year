package kevinlee.newyear.sheet

import hedgehog.*
import hedgehog.runner.*

object AffineSpec extends Properties {

  override def tests: List[Test] = List(
    property("the inverse takes each point back", back),
    property("andThen is one movement after the other", chain),
    property("the size is the size of the scale, also after a turn", size),
    example("a thing with no size has no way back", flat),
    property("the area after a movement has all the moved points", area),
  )

  private val genNumber: Gen[Double] = Gen.double(Range.linearFrac(-50.0, 50.0))
  private val genScale: Gen[Double]  = Gen.double(Range.linearFrac(0.2, 8.0))

  private val genAffine: Gen[Affine] = for {
    x     <- genNumber
    y     <- genNumber
    scale <- genScale
    angle <- Gen.double(Range.linearFrac(-3.0, 3.0))
  } yield Affine.moved(x, y).turn(angle).scale(scale, scale)

  private def near(a: Double, b: Double): Result = Result.diff(a, b)((p, q) => math.abs(p - q) < 1e-6)

  def back: Property =
    for {
      m <- genAffine.log("m")
      x <- genNumber.log("x")
      y <- genNumber.log("y")
    } yield m.inverse.fold(Result.failure) { i =>
      val (p, q) = (m.x(x, y), m.y(x, y))
      Result.all(List(near(i.x(p, q), x), near(i.y(p, q), y)))
    }

  def chain: Property =
    for {
      m <- genAffine.log("m")
      n <- genAffine.log("n")
      x <- genNumber.log("x")
      y <- genNumber.log("y")
    } yield {
      val both = m.andThen(n)
      Result.all(
        List(
          near(both.x(x, y), m.x(n.x(x, y), n.y(x, y))),
          near(both.y(x, y), m.y(n.x(x, y), n.y(x, y))),
        )
      )
    }

  def size: Property =
    for {
      k     <- genScale.log("k")
      angle <- genNumber.log("angle")
    } yield near(Affine.turned(angle).scale(k, k).size, k)

  def flat: Result = Affine.scaled(0.0, 1.0).inverse ==== None

  def area: Property =
    for {
      m <- genAffine.log("m")
      u <- Gen.double(Range.linearFrac(0.0, 1.0)).log("u")
      v <- Gen.double(Range.linearFrac(0.0, 1.0)).log("v")
    } yield {
      val (x, y) = (m.x(u * 10.0, v * 20.0), m.y(u * 10.0, v * 20.0))
      Result.assert(Area(0, 0, 10, 20).after(m).grown(1e-6).covers(Area(x, y, x + 1e-9, y + 1e-9)))
    }
}
