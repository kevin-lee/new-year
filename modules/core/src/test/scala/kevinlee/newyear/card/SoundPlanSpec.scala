package kevinlee.newyear.card

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object SoundPlanSpec extends Properties {

  override def tests: List[Test] = List(
    example("the bells ring when the picture shows it", bells),
    example("each burst has its sound at the same moment", bursts),
    example("the sounds are in order and in the time of the card", order),
    example("Skip plays only the sounds of the sunrise", skip),
    example("the music ends with the card", musicEnd),
    example("the chords and notes are the tunes, and the first one comes after the start of the sunrise", tunes),
  )

  def bells: Result = Result.all(
    List(
      SoundPlan.all.filter(_.sound === CardSound.KoreanBell).map(_.at) ==== List(CardTime.Strike, CardTime.Strike2),
      SoundPlan.all.filter(_.sound === CardSound.BigBen).map(_.at) ==== List(CardTime.Midnight),
      SoundPlan.all.filter(_.sound === CardSound.Tear).map(_.at) ==== List(CardTime.Tear),
    )
  )

  def bursts: Result =
    SoundPlan.all.collect { case SoundCue(at, CardSound.Burst(_, take)) => (take, at) }.sorted ====
      Fireworks.shells.toList.map(shell => (shell.id, shell.burst))

  def order: Result = {
    val times = SoundPlan.all.map(_.at)
    Result.all(List(times ==== times.sorted, Result.assert(times.forall(t => t >= 0.0 && t <= CardTime.Duration))))
  }

  def skip: Result = Result.assert(
    SoundPlan.from(CardTime.Dawn).nonEmpty && SoundPlan.from(CardTime.Dawn).forall { cue =>
      cue.sound match {
        case CardSound.Wave | CardSound.Chord(_) | CardSound.Note(_) | CardSound.MusicEnd => true
        case CardSound.Fuse | CardSound.Rocket | CardSound.Burst(_, _) | CardSound.SeoulPad | CardSound.KoreanBell |
            CardSound.Tick(_) | CardSound.BigBen | CardSound.Tear | CardSound.Pen =>
          false
      }
    }
  )

  def musicEnd: Result =
    SoundPlan.all.filter(_.sound === CardSound.MusicEnd).map(_.at) ==== List(CardTime.Duration)

  def tunes: Result = {
    val found = SoundPlan.all.filter(_.sound.isTune)
    Result.all(
      List(
        found ==== SoundPlan.all.filter { cue =>
          cue.sound match {
            case CardSound.Chord(_) | CardSound.Note(_) => true
            case CardSound.Fuse | CardSound.Rocket | CardSound.Burst(_, _) | CardSound.SeoulPad | CardSound.KoreanBell |
                CardSound.Tick(_) | CardSound.BigBen | CardSound.Tear | CardSound.Pen | CardSound.Wave |
                CardSound.MusicEnd =>
              false
          }
        },
        found.headOption.map(_.at) ==== SoundPlan.FirstTune.some,
        Result.assert(SoundPlan.FirstTune > CardTime.Dawn + 0.5),
      )
    )
  }
}
