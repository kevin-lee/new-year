package kevinlee.newyear.card

import hedgehog.*
import hedgehog.runner.*

object FireworksSpec extends Properties {

  override def tests: List[Test] = List(
    example("2 bursts are at least 0.4 seconds apart", gaps),
    example("there are never more than 3 flashes in 1 second", flashes),
    example("each firework has all its stars", stars),
    property("a star starts at the middle of its firework", startsInMiddle),
    property("a star falls at the end", falls),
    property("the light on the buildings is from 0 to 1", glow),
    example("the first burst is the one of the rocket", firstBurst),
    example("the last burst has some time before Seoul comes", inSydney),
  )

  private val bursts: List[Double] = Fireworks.shells.toList.map(_.burst).sorted

  def gaps: Result = Result.all(
    bursts.zip(bursts.drop(1)).map {
      case (a, b) => Result.assert(b - a >= Fireworks.ShortestGap - 1e-9).log(s"$a and $b")
    }
  )

  /** WCAG 2.3.1: each second that starts with a burst has the most bursts. */
  def flashes: Result = Result.all(
    bursts.map(start => Result.assert(bursts.count(t => t >= start && t < start + 1.0) <= 3).log(s"from $start"))
  )

  def stars: Result = Fireworks.shells.map(_.stars.length) ==== Fireworks.shells.map(_.kind.stars)

  /** A star and the kind of its firework. */
  private val genStar: Gen[(ShellKind, Star)] =
    Gen.elementUnsafe(Fireworks.shells.toList.flatMap(shell => shell.stars.toList.map((shell.kind, _))))

  def startsInMiddle: Property =
    for {
      found <- genStar.forAll
      (kind, star) = found
    } yield Fireworks.flight(kind, star, 0.0) ==== ((0.0, 0.0))

  def falls: Property =
    for {
      found <- genStar.forAll
      (kind, star) = found
      (_, before)  = Fireworks.flight(kind, star, kind.life)
      (_, after)   = Fireworks.flight(kind, star, kind.life + 1.0)
    } yield Result.assert(after > before).log(s"$before and then $after")

  def glow: Property =
    for {
      t <- Gen.double(Range.linearFrac(0.0, CardTime.Duration)).forAll
      strength = Fireworks.glowAt(t).strength
    } yield Result.assert(strength >= 0.0 && strength <= 1.0)

  def firstBurst: Result = bursts.headOption ==== Some(CardTime.Burst)

  def inSydney: Result = Result.assert(bursts.forall(_ <= CardTime.Seoul - 0.5 + 1e-9))
}
