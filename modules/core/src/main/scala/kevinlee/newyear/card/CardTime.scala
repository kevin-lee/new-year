package kevinlee.newyear.card

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.newyear.card.Ease.*

/** The place that the card shows. */
enum CardPlace derives Eq, Show {
  case Sydney
  case Seoul
  case London
}

/** The name of a place and its clock, in the corner of the picture. */
final case class PlaceLabel(place: CardPlace, clock: String) derives Eq, Show

/** The parts of the card that change the buttons on it. */
enum CardStage derives Eq, Show {

  /** The rocket waits for the tap. */
  case Waiting

  /** The journey, with the button that skips it. */
  case Journey

  /** The sun rises, and the letters come. */
  case Sunrise

  /** The whole message is there, with the buttons below it. */
  case Ended
}

/** The timeline of the card, in seconds after the tap. It is shorter than the one of the mock-up, which has 1 more second of
  * fireworks, a slower close-up in Seoul and a slower circle on the calendar.
  */
object CardTime {

  val Duration: Double = 34.3

  val Lift: Double  = 0.4
  val Burst: Double = 2.2

  val Seoul: Double   = 5.2
  val Push: Double    = 6.6
  val Close: Double   = 8.1
  val Strike: Double  = 9.5
  val Strike2: Double = 13.0

  val Iris: Double       = 14.9
  val London: Double     = 16.7
  val Zoom: Double       = 17.2
  val HandsStart: Double = 16.7
  val Midnight: Double   = 19.9
  val Dive: Double       = 21.5

  val Calendar: Double = 22.9
  val Tear: Double     = 24.2
  val TearTime: Double = 0.9

  /** The pen draws the circle from [[Mark]] to [[Marked]]. */
  val Mark: Double   = 25.1
  val Marked: Double = 25.8

  /** The circle falls from [[Dawn]] to [[Sink]], and the room of the calendar goes away in [[RoomFade]] seconds. */
  val Dawn: Double       = 26.0
  val RoomFade: Double   = 1.0
  val Sink: Double       = 27.4
  val RiseStart: Double  = 27.5
  val RiseEnd: Double    = 30.5
  val Words: Double      = 29.1
  val Spread: Double     = 1.95
  val LetterTime: Double = 1.1
  val End: Double        = 32.9

  /** The time of a push to the bell. */
  private val Forward: Double = 0.55

  /** One push of the log: 0 at rest, below 0 pulled back, 1 when it touches the bell at `strike`. `back` is the time to pull
    * it back.
    */
  private def swing(t: Double, strike: Double, back: Double): Double = {
    val push = strike - Forward
    if (t < push - back) 0.0
    else if (t < push) -1.15 * ease(seg(t, push - back, push))
    else if (t < strike) lerp(-1.15, 1.0, math.pow(seg(t, push, strike), 2.0))
    else math.exp(-(t - strike) * 1.2) * math.cos((t - strike) * 2.6)
  }

  /** The third push starts as soon after the second ring as the second push after the first one, so the log never stops. It
    * takes more time, because the picture changes to London, and it would touch the bell when London covers all of Seoul.
    */
  def logSwing(t: Double): Double = {
    val rest = Strike2 - Strike - 1.7
    val two  = lerp(swing(t, Strike, 0.95), swing(t, Strike2, 0.95), seg(t, Strike + rest, Strike + rest + 0.3))
    lerp(two, swing(t, London, London - Forward - Strike2 - rest), seg(t, Strike2 + rest, Strike2 + rest + 0.3))
  }

  /** The seconds after the last ring of the bell. Before the first ring it is below 0. */
  def sinceHit(t: Double): Double = t - (if (t >= Strike2) Strike2 else Strike)

  /** The minutes after 23:00 on Big Ben. The last 5 minutes of the year take only some seconds. */
  def minutes(t: Double): Double = 55.0 + 5.0 * ease(seg(t, HandsStart, Midnight))

  def minuteAngle(t: Double): Double = minutes(t) / 60.0 * Tau
  def hourAngle(t: Double): Double   = (23.0 + minutes(t) / 60.0) / 12.0 * Tau

  /** How far the letter `index` of `count` is on its way out of the sea. */
  def letterRise(t: Double, index: Int, count: Int): Double = {
    val start = Words + index.toDouble / count.toDouble * Spread
    out(seg(t, start, start + LetterTime))
  }

  /** The label while a place shows, or nothing between the places. */
  def labelAt(t: Double): Option[PlaceLabel] = {
    val beforeMidnight = "23:59"
    val midnight       = "00:00"
    if (t < Seoul - 0.3) PlaceLabel(CardPlace.Sydney, if (t < Burst) beforeMidnight else midnight).some
    else if (t >= Seoul + 1.2 && t < Iris)
      PlaceLabel(CardPlace.Seoul, if (t < Strike) beforeMidnight else midnight).some
    else if (t >= London && t < Dive) {
      val now = minutes(t)
      PlaceLabel(CardPlace.London, if (now >= 60.0) midnight else s"23:${now.toInt}").some
    } else none[PlaceLabel]
  }

  /** The stage of a card that somebody started. */
  def stageAt(t: Double): CardStage =
    if (t >= End) CardStage.Ended else if (t >= Dawn) CardStage.Sunrise else CardStage.Journey
}
