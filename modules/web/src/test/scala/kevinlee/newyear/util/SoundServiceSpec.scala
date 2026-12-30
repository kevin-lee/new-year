package kevinlee.newyear.util

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.card.{CardSound, CardTime, Fireworks, SoundPlan}
import kevinlee.newyear.sheet.FrameStep

import scala.scalajs.js
import scala.util.Try

/** Tests of [[SoundService]] in Node.js. Node.js has no `AudioContext`, so the tests set stubs on `globalThis` and remove
  * them at the end. A [[SoundService]] keeps its `AudioContext`, so each test makes a new one.
  */
object SoundServiceSpec extends Properties {

  override def tests: List[Test] = List(
    example("with no AudioContext, no function fails, and the recordings are not downloaded", missing),
    example("when the browser refuses the AudioContext, no function fails, and the tap tries again", refused),
    example("an error of a sound ends the sound until the next start of the card", brokenSound),
    example("each sound of the plan plays when its time comes", wholePlan),
    property("Skip ends the sounds before it, and the sounds of the sunrise play", skip),
    example("the music starts once, with the tap, and it is quieter than the other sounds", musicStart),
    example("the music gets silent in the seconds after the card, and then it stops", musicEnd),
    property("Skip does not stop, restart or change the music", musicAtSkip),
    example(
      "the chords and notes of the sunrise are silent with the music, and the other sounds play",
      sunriseWithMusic
    ),
    property("music that comes late starts only before the first chord", lateMusic),
    example("the end of the card ends the music, and the next start plays it again", musicAgain),
    example("an error of a sound also ends the music", musicAfterError),
  )

  private val global: js.Dynamic = js.Dynamic.global.globalThis

  /** Runs `run` with stubs that write their steps to the result, and with `make` as the constructor of `AudioContext`. */
  private def stepsOf(make: Option[js.Array[String] => js.Any])(run: => Unit): List[String] = {
    val steps                                               = js.Array[String]()
    val fetch                                               = global.fetch
    val noNetwork: js.Function1[js.Any, js.Promise[js.Any]] = { _ =>
      val _ = steps.push("download")
      js.Promise.reject("no network")
    }
    global.updateDynamic("fetch")(noNetwork)
    make.foreach { made =>
      // A `ThisFunction` is a JavaScript `function`, so `new` accepts it. The object that it gives is the new object.
      val constructor: js.ThisFunction0[js.Any, js.Any] = _ => made(steps)
      global.updateDynamic("AudioContext")(constructor)
    }
    try run
    finally {
      global.updateDynamic("fetch")(fetch)
      val _ = js.special.delete(global, "AudioContext")
    }
    steps.toList
  }

  private def survives(name: String)(run: => Unit): Result =
    Result.assert(Try(run).isSuccess).log(s"$name must not fail")

  /** All that the player calls while a card plays. */
  private def wholeCard(): Result = {
    val service = new SoundService()
    Result.all(
      List(
        survives("load")(service.load()),
        survives("unlock")(service.unlock()),
        survives("startAt")(service.startAt(0.0)),
        survives("advance")(service.advance(0.0)),
        survives("pause")(service.pause()),
        survives("continue")(service.continue()),
        survives("stop")(service.stop()),
      )
    )
  }

  def missing: Result = {
    val results = js.Array[Result]()
    val steps   = stepsOf(None) {
      val _ = results.push(wholeCard())
    }
    Result.all((steps ==== Nil) :: results.toList)
  }

  def refused: Result = {
    val results = js.Array[Result]()
    val steps   = stepsOf(Some { steps =>
      val _ = steps.push("refused")
      sys.error("NotSupportedError")
    }) {
      val _ = results.push(wholeCard())
    }
    // `load` tries it first, and `unlock` tries it again.
    Result.all((steps ==== List("refused", "refused")) :: results.toList)
  }

  /** An `AudioContext` that starts, but every sound of it fails. It has no `suspend`, and it fails when it goes on after a
    * pause. Its volume can change only at once, so [[SoundService.stop]] fails too.
    */
  private def broken(steps: js.Array[String]): js.Any = {
    def step(name: String): js.Function0[Unit]   = () => {
      val _ = steps.push(name)
    }
    val connect: js.Function1[js.Any, Unit]      = _ => ()
    val createGain: js.Function0[js.Any]         = () => {
      val _ = steps.push("gain")
      js.Dynamic.literal(gain = js.Dynamic.literal(value = 1.0), connect = connect, disconnect = step("silence"))
    }
    val createBufferSource: js.Function0[js.Any] = () => {
      val _ = steps.push("sound")
      sys.error("no sound")
    }
    val resume: js.Function0[Unit]               = () => {
      val again = steps.contains("resume")
      val _     = steps.push("resume")
      if (again) sys.error("no resume") else ()
    }
    val _                                        = steps.push("context")
    js.Dynamic
      .literal(
        currentTime = 0.0,
        destination = js.Dynamic.literal(),
        resume = resume,
        createGain = createGain,
        createBufferSource = createBufferSource,
      )
  }

  def brokenSound: Result = {
    val results = js.Array[Result]()
    val service = new SoundService()
    // A frozen object refuses the new value of `type`.
    val session = js.Dynamic.literal(value = js.Object.freeze(js.Object()), configurable = true)
    val _       = js.Dynamic.global.Object.defineProperty(global.navigator, "audioSession", session)
    val steps   = stepsOf(Some(broken)) {
      val _ = results.push(
        survives("load")(service.load()),
        survives("unlock")(service.unlock()),
        survives("startAt")(service.startAt(0.0)),
        survives("the first advance")(service.advance(0.0)),
        survives("the second advance")(service.advance(0.0)),
        survives("the second startAt")(service.startAt(0.0)),
        survives("the advance after it")(service.advance(0.0)),
        survives("the third startAt")(service.startAt(0.0)),
        survives("stop")(service.stop()),
        survives("pause")(service.pause()),
        survives("continue")(service.continue()),
      )
    }
    val _       = js.special.delete(global.navigator, "audioSession")
    val card    = List("gain", "sound", "silence")
    Result.all(
      (steps ==== (List("context") ++ List
        .fill(5)("download") ++ List("resume") ++ card ++ card ++ List("gain", "silence", "resume"))) :: results.toList
    )
  }

  /** The seconds of the card in steps of 1 frame, from `from` until `to`. */
  private def frames(from: Double, to: Double): List[Double] =
    List.unfold(from)(t => Option.when(t < to)((t, t + FrameStep.Longest)))

  private def play(service: SoundService, audio: FakeAudio, from: Double, to: Double): Unit =
    frames(from, to).foreach { t =>
      audio.moveTo(t)
      service.advance(t)
    }

  /** Runs `run` with a [[SoundService]] that has all recordings. The ones in `held` arrive only with [[FakeAudio.release]]. */
  private def withAudio(held: Set[String])(run: (SoundService, FakeAudio) => Result): Result = {
    val audio = new FakeAudio(held)
    audio.install()
    try {
      val service = new SoundService()
      service.load()
      service.unlock()
      run(service, audio)
    } finally audio.remove()
  }

  /** The tones of the chords and notes of the sunrise. Each one starts with an oscillator. */
  private val tunes: List[Double] = SoundPlan.all.map(_.sound).flatMap {
    case CardSound.Chord(tones) => tones
    case CardSound.Note(tone) => List(tone)
    case CardSound.Fuse | CardSound.Rocket | CardSound.Burst(_, _) | CardSound.SeoulPad | CardSound.KoreanBell |
        CardSound.Tick(_) | CardSound.BigBen | CardSound.Tear | CardSound.Pen | CardSound.Wave | CardSound.MusicEnd =>
      Nil
  }

  private val Music: String = "morning-hope.mp3"

  def wholePlan: Result = withAudio(Set(Music)) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, CardTime.Duration)
    Result.all(
      List(
        audio.sourcesOf("korean-bell.mp3").length ==== 2,
        audio.sourcesOf("big-ben.mp3").length ==== 1,
        audio.sourcesOf("paper.mp3").length ==== 1,
        audio.sourcesOf("fireworks.mp3").length ==== Fireworks.shells.length,
        tunes.diff(audio.tones) ==== Nil,
      )
    )
  }

  def skip: Property = for {
    at <- Gen.double(Range.linearFrac(0.0, CardTime.Dawn)).log("at")
  } yield withAudio(Set(Music)) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, at)
    val before = audio.outputs
    service.startAt(CardTime.Dawn)
    play(service, audio, CardTime.Dawn, CardTime.Duration)
    Result.all(
      List(
        before.map(_.isCut) ==== List(true),
        audio.outputs.map(_.isCut) ==== List(true, false),
        tunes.diff(audio.tones) ==== Nil,
      )
    )
  }

  /** The changes of the volume of the music. The source goes to this volume first. */
  private def volumeOf(source: FakeAudio.Source): List[FakeAudio.Change] =
    source.next.toOption.toList.collect { case gain: FakeAudio.Gain => gain.gain.changes.toList }.flatten

  def musicStart: Result = withAudio(Set.empty) { (service, audio) =>
    val before = audio.sourcesOf(Music).length
    service.startAt(0.0)
    play(service, audio, 0.0, CardTime.Duration)
    val music  = audio.sourcesOf(Music)
    Result.all(
      List(
        before ==== 0,
        music.map(_.starts.toList) ==== List(List(0.0)),
        Result.assert(music.flatMap(volumeOf).headOption.exists(change => change.value > 0.0 && change.value < 0.5)),
        music.map(_.output.isCut) ==== List(false),
      )
    )
  }

  def musicEnd: Result = withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, CardTime.Duration)
    val changes = audio.sourcesOf(Music).flatMap(volumeOf)
    val near    = (a: Double, b: Double) => math.abs(a - b) < 0.001
    changes.takeRight(2) match {
      case List(full, silent) =>
        Result.all(
          List(
            Result.assert(near(full.at, CardTime.Duration)).log(s"the fade starts at ${full.at}"),
            changes.headOption.map(_.value) ==== full.value.some,
            Result.assert(near(silent.at, CardTime.Duration + 4.0)).log(s"the fade ends at ${silent.at}"),
            silent.value ==== 0.0,
            Result.assert(audio.sourcesOf(Music).flatMap(_.stops.toList).forall(_ >= silent.at)),
            audio.sourcesOf(Music).map(_.stops.length) ==== List(1),
          )
        )
      case _ => Result.failure.log(s"no fade: $changes")
    }
  }

  def musicAtSkip: Property = for {
    at <- Gen.double(Range.linearFrac(0.1, CardTime.Dawn)).log("at")
  } yield withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, at)
    service.startAt(CardTime.Dawn)
    play(service, audio, CardTime.Dawn, CardTime.Dawn + 2.0)
    val music = audio.sourcesOf(Music)
    Result.all(
      List(
        music.map(_.starts.toList) ==== List(List(0.0)),
        music.map(_.stops.toList) ==== List(Nil),
        music.map(_.output.isCut) ==== List(false),
        music.map(volumeOf(_).length) ==== List(1),
        audio.outputs.count(!_.isCut) ==== 2,
      )
    )
  }

  def sunriseWithMusic: Result = withAudio(Set.empty) { (service, audio) =>
    service.startAt(CardTime.Dawn)
    play(service, audio, CardTime.Dawn, CardTime.Duration)
    Result.all(
      List(
        audio.tones ==== Nil,
        audio.sourcesOf("noise").length ==== SoundPlan.all.count(_.sound === CardSound.Wave),
      )
    )
  }

  def lateMusic: Property = for {
    at <- Gen.double(Range.linearFrac(0.0, CardTime.Duration)).log("at")
  } yield withAudio(Set(Music)) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, at)
    audio.release()
    play(service, audio, at, CardTime.Duration)
    val hasMusic = audio.sourcesOf(Music).nonEmpty
    val hasTunes = tunes.diff(audio.tones).isEmpty
    val soon     = math.abs(at - SoundPlan.FirstTune) < 0.5
    Result.all(
      List(
        // Never both, and never none of them.
        hasTunes ==== !hasMusic,
        Result.assert(soon || hasMusic === at < SoundPlan.FirstTune),
      )
    )
  }

  def musicAgain: Result = withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, 3.0)
    service.stop()
    val stopped = audio.sourcesOf(Music).map(_.output.isCut)
    service.startAt(0.0)
    play(service, audio, 0.0, 3.0)
    Result.all(
      List(
        stopped ==== List(true),
        audio.sourcesOf(Music).map(_.output.isCut) ==== List(true, false),
      )
    )
  }

  def musicAfterError: Result = withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, 1.0)
    audio.break()
    play(service, audio, 1.0, CardTime.Duration)
    Result.all(
      List(
        audio.sourcesOf(Music).map(_.output.isCut) ==== List(true),
        audio.outputs.filterNot(_.isCut).length ==== 0,
      )
    )
  }
}
