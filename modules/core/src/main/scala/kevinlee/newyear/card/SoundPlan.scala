package kevinlee.newyear.card

import cats.derived.*
import cats.{Eq, Show}

/** A sound of the card. */
enum CardSound derives Eq, Show {
  case Fuse
  case Rocket

  /** `size` is the size of the firework, and `take` is the recording for it. */
  case Burst(size: Double, take: Int)
  case SeoulPad
  case KoreanBell
  case Tick(even: Boolean)
  case BigBen
  case Tear
  case Pen
  case Wave
  case Chord(tones: List[Double])
  case Note(tone: Double)

  /** The background music starts to get silent. */
  case MusicEnd

  /** Whether it is a part of the generated tune of the sunrise. The tune is in another key than the background music, so
    * only one of them plays.
    */
  def isTune: Boolean = this match {
    case Chord(_) | Note(_) => true
    case Fuse | Rocket | Burst(_, _) | SeoulPad | KoreanBell | Tick(_) | BigBen | Tear | Pen | Wave | MusicEnd => false
  }
}

/** A sound and its time in seconds after the tap. */
final case class SoundCue(at: Double, sound: CardSound) derives Eq, Show

/** All sounds of the card, on the timeline of the picture. */
object SoundPlan {

  private val sydney: List[SoundCue] =
    List(SoundCue(0.0, CardSound.Fuse), SoundCue(CardTime.Lift, CardSound.Rocket)) ++
      Fireworks.shells.toList.map(shell => SoundCue(shell.burst, CardSound.Burst(shell.size, shell.id)))

  private val seoul: List[SoundCue] = List(
    SoundCue(CardTime.Seoul - 0.2, CardSound.SeoulPad),
    SoundCue(CardTime.Strike, CardSound.KoreanBell),
    SoundCue(CardTime.Strike2, CardSound.KoreanBell),
  )

  private val london: List[SoundCue] =
    List.tabulate(13) { i =>
      val at = Ease.lerp(CardTime.HandsStart, CardTime.Midnight, i / 13.0) + 0.05
      SoundCue(at, CardSound.Tick(i % 2 < 1))
    } :+ SoundCue(CardTime.Midnight, CardSound.BigBen)

  private val calendar: List[SoundCue] =
    List(SoundCue(CardTime.Tear, CardSound.Tear), SoundCue(CardTime.Mark, CardSound.Pen))

  private val sunrise: List[SoundCue] =
    List.tabulate(3)(i => SoundCue(CardTime.Dawn + 1.0 + i * 3.0, CardSound.Wave)) ++
      List(
        -0.3 -> List(130.8, 196.0),
        1.0  -> List(130.8, 196.0, 329.6),
        2.3  -> List(174.6, 261.6, 440.0),
        3.7  -> List(196.0, 293.7, 493.9),
        5.1  -> List(130.8, 261.6, 392.0, 659.3),
      ).map { case (after, tones) => SoundCue(CardTime.RiseStart + after, CardSound.Chord(tones)) } ++
      List(523.0, 587.0, 659.0, 784.0, 880.0, 784.0, 988.0, 1047.0, 880.0, 1175.0, 1319.0, 1047.0).zipWithIndex.map {
        case (tone, i) => SoundCue(CardTime.Words + 0.1 + i * 0.25, CardSound.Note(tone))
      }

  val all: List[SoundCue] =
    (sydney ++ seoul ++ london ++ calendar ++ sunrise :+ SoundCue(CardTime.Duration, CardSound.MusicEnd)).sortBy(_.at)

  /** The time of the first chord. Background music that is not there by then does not start. */
  val FirstTune: Double = all.find(_.sound.isTune).fold(CardTime.Duration)(_.at)

  /** The sounds that start at `t` or later. */
  def from(t: Double): List[SoundCue] = all.filter(_.at >= t)
}
