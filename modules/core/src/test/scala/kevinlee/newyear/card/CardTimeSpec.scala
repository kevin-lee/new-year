package kevinlee.newyear.card

import hedgehog.*
import hedgehog.runner.*

object CardTimeSpec extends Properties {

  override def tests: List[Test] = List(
    example("the times are the ones of the approved timeline", approvedTimes),
    example("the log touches the bell exactly at each ring", ringsTouch),
    property("the log never goes through the bell", logStaysOutside),
    property("the log never stops after the first ring, until London covers it", logKeepsMoving),
    example("the third ring would come when London covers all of Seoul", thirdRing),
    example("both hands of Big Ben point to 12 at midnight", midnight),
    property("the hands never go back", handsGoForward),
    example("the label follows the places and the clocks", labels),
    example("the stages of the card", stages),
    property("each letter rises and stays", lettersRise),
    example("all letters are there before the buttons come", lettersBeforeEnd),
  )

  private val genTime: Gen[Double] = Gen.double(Range.linearFrac(0.0, CardTime.Duration))

  def approvedTimes: Result = {
    import CardTime.*
    List(Lift, Burst, Seoul, Push, Close, Strike, Strike2, Iris, London, Zoom, Midnight, Dive, Calendar, Tear, Mark) ++
      List(Marked, Dawn, Sink, RiseStart, RiseEnd, Words, End, Duration) ====
      List(0.4, 2.2, 5.2, 6.6, 8.1, 9.5, 13.0, 14.9, 16.7, 17.2, 19.9, 21.5, 22.9, 24.2, 25.1) ++
      List(25.8, 26.0, 27.4, 27.5, 30.5, 29.1, 32.9, 34.3)
  }

  private def near(a: Double, b: Double): Result = Result.assert(math.abs(a - b) < 1e-9).log(s"$a is not $b")

  def ringsTouch: Result =
    Result.all(List(CardTime.Strike, CardTime.Strike2).map(at => near(CardTime.logSwing(at), 1.0)))

  def logStaysOutside: Property =
    for {
      t <- genTime.forAll
      swing = CardTime.logSwing(t)
    } yield Result.assert(swing <= 1.0 && swing >= -1.2).log(swing.toString)

  def logKeepsMoving: Property =
    for {
      t <- Gen.double(Range.linearFrac(CardTime.Strike, CardTime.London - 0.6)).forAll
      places = List.tabulate(13)(i => CardTime.logSwing(t + i * 0.05))
    } yield Result.assert(places.max - places.min > 0.05).log(s"${places.min} to ${places.max}")

  def thirdRing: Result = Result.all(
    List(
      near(CardTime.logSwing(CardTime.London), 1.0),
      Result.assert(CardTime.logSwing(CardTime.London - 0.6) < -1.0),
    )
  )

  def midnight: Result = Result.all(
    List(
      near(CardTime.minuteAngle(CardTime.Midnight), Ease.Tau),
      near(CardTime.hourAngle(CardTime.Midnight), 2.0 * Ease.Tau),
      near(CardTime.minutes(CardTime.HandsStart), 55.0),
    )
  )

  def handsGoForward: Property =
    for {
      a <- genTime.forAll
      b <- genTime.forAll
    } yield Result.assert(CardTime.minutes(math.min(a, b)) <= CardTime.minutes(math.max(a, b)))

  def labels: Result = {
    def label(t: Double): Option[(CardPlace, String)] = CardTime.labelAt(t).map(found => (found.place, found.clock))
    Result.all(
      List(
        label(0.0) ==== Some((CardPlace.Sydney, "23:59")),
        label(CardTime.Burst) ==== Some((CardPlace.Sydney, "00:00")),
        label(5.5) ==== None,
        label(8.0) ==== Some((CardPlace.Seoul, "23:59")),
        label(CardTime.Strike) ==== Some((CardPlace.Seoul, "00:00")),
        label(16.0) ==== None,
        label(CardTime.London) ==== Some((CardPlace.London, "23:55")),
        label(CardTime.Midnight) ==== Some((CardPlace.London, "00:00")),
        label(25.9) ==== None,
      )
    )
  }

  def stages: Result =
    List(0.0, 25.9, CardTime.Dawn, CardTime.End, CardTime.Duration).map(CardTime.stageAt) ====
      List(CardStage.Journey, CardStage.Journey, CardStage.Sunrise, CardStage.Ended, CardStage.Ended)

  def lettersRise: Property =
    for {
      count <- Gen.int(Range.linear(1, 200)).forAll
      index <- Gen.int(Range.linear(0, count - 1)).forAll
      a     <- genTime.forAll
      b     <- genTime.forAll
      first  = CardTime.letterRise(math.min(a, b), index, count)
      second = CardTime.letterRise(math.max(a, b), index, count)
    } yield Result.assert(first >= 0.0 && first <= second && second <= 1.0)

  def lettersBeforeEnd: Result = near(CardTime.letterRise(CardTime.End, 199, 200), 1.0)
}
