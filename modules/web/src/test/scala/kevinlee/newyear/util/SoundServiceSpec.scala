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
    example("the music starts once, during the tap, and it is quieter than the other sounds", musicStart),
    example("the music plays after the card until the end of the song, and it does not start again", musicEnd),
    property("the music waits while the page is hidden, also after the card", musicPause),
    example("a pause after the end of the song does not start it again", pauseAfterMusic),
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
        .fill(4)("download") ++ List("resume") ++ card ++ card ++ List("gain", "silence", "resume"))) :: results.toList
    )
  }

  /** The seconds of the card in steps of 1 frame, from `from` until `to`. */
  private def frames(from: Double, to: Double): List[Double] =
    List.unfold(from)(t => Option.when(t < to)((t, t + FrameStep.Longest)))

  private def play(service: SoundService, audio: FakeAudio, from: Double, to: Double): Unit =
    frames(from, to).foreach { t =>
      service.advance(t)
      audio.passes(FrameStep.Longest)
    }

  /** Runs `run` with a [[SoundService]] that has all recordings. The ones in `held` arrive only with [[FakeAudio.release]]. */
  private def withNewAudio(held: Set[String])(run: (SoundService, FakeAudio) => Result): Result = {
    val audio = new FakeAudio(held)
    audio.install()
    try run(new SoundService(), audio)
    finally audio.remove()
  }

  /** The same, after the tap. */
  private def withAudio(held: Set[String])(run: (SoundService, FakeAudio) => Result): Result =
    withNewAudio(held) { (service, audio) =>
      service.load()
      service.unlock()
      run(service, audio)
    }

  /** The tones of the chords and notes of the sunrise. Each one starts with an oscillator. */
  private val tunes: List[Double] = SoundPlan.all.map(_.sound).flatMap {
    case CardSound.Chord(tones) => tones
    case CardSound.Note(tone) => List(tone)
    case CardSound.Fuse | CardSound.Rocket | CardSound.Burst(_, _) | CardSound.SeoulPad | CardSound.KoreanBell |
        CardSound.Tick(_) | CardSound.BigBen | CardSound.Tear | CardSound.Pen | CardSound.Wave =>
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
    // The first one is the output of the song.
    val before = audio.outputs
    service.startAt(CardTime.Dawn)
    play(service, audio, CardTime.Dawn, CardTime.Duration)
    Result.all(
      List(
        before.map(_.isCut) ==== List(false, true),
        audio.outputs.map(_.isCut) ==== List(false, true, false),
        tunes.diff(audio.tones) ==== Nil,
      )
    )
  }

  /** How far the song is, and whether it plays. */
  private def songs(audio: FakeAudio): List[(Long, Boolean)] =
    audio.playersOf(Music).map(song => (math.round(song.currentTime), !song.paused && !song.ended))

  def musicStart: Result = withNewAudio(Set.empty) { (service, audio) =>
    service.load()
    val before  = songs(audio)
    service.unlock()
    // The browser accepts the start only during the tap, so it is before the first frame.
    val tapped  = songs(audio)
    service.startAt(0.0)
    play(service, audio, 0.0, 10.0)
    val volumes = audio.playersOf(Music).flatMap(audio.streamOf).map(_.output).collect {
      case gain: FakeAudio.Gain => gain.gain.changes.toList.lastOption.map(_.value)
    }
    Result.all(
      List(
        before ==== List((0L, false)),
        tapped ==== List((0L, true)),
        songs(audio) ==== List((10L, true)),
        Result.assert(volumes.flatten.length === 1 && volumes.flatten.forall(v => v > 0.0 && v < 0.5)).log(s"$volumes"),
      )
    )
  }

  def musicEnd: Result = withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, CardTime.Duration)
    audio.passes(100.0)
    val later = (songs(audio), service.hasMusic)
    audio.passes(100.0)
    val over  = (songs(audio), service.hasMusic)
    Result.all(List(later ==== ((List((134L, true)), true)), over ==== ((List((200L, false)), false))))
  }

  def musicPause: Property = for {
    at <- Gen.double(Range.linearFrac(1.0, CardTime.Duration + 100.0)).log("at")
  } yield withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, math.min(at, CardTime.Duration))
    audio.passes(math.max(0.0, at - CardTime.Duration))
    val before = songs(audio).map { case (t, _) => t }
    service.pause()
    audio.passes(30.0)
    val hidden = songs(audio)
    service.continue()
    val back   = songs(audio)
    Result.all(List(before.length ==== 1, hidden ==== before.map((_, false)), back ==== before.map((_, true))))
  }

  def pauseAfterMusic: Result = withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    audio.passes(300.0)
    service.pause()
    service.continue()
    songs(audio) ==== List((200L, false))
  }

  def musicAtSkip: Property = for {
    at <- Gen.double(Range.linearFrac(0.1, CardTime.Dawn)).log("at")
  } yield withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, at)
    val before = audio.playersOf(Music).map(_.currentTime)
    service.startAt(CardTime.Dawn)
    val after  = audio.playersOf(Music).map(_.currentTime)
    play(service, audio, CardTime.Dawn, CardTime.Dawn + 2.0)
    Result.all(
      List(
        after ==== before,
        songs(audio).map { case (_, plays) => plays } ==== List(true),
        audio.playersOf(Music).flatMap(audio.streamOf).map(_.output.isCut) ==== List(false),
      )
    )
  }

  def sunriseWithMusic: Result = withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    audio.passes(1.0)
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
    audio.passes(5.0)
    val hasTunes = tunes.diff(audio.tones).isEmpty
    val soon     = math.abs(at - SoundPlan.FirstTune) < 0.5
    Result.all(
      List(
        // Never both, and never none of them.
        hasTunes ==== !service.hasMusic,
        Result.assert(soon || service.hasMusic === at < SoundPlan.FirstTune),
      )
    )
  }

  def musicAgain: Result = withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, 3.0)
    service.stop()
    audio.passes(5.0)
    val stopped = songs(audio)
    service.unlock()
    service.startAt(0.0)
    play(service, audio, 0.0, 2.0)
    Result.all(List(stopped ==== List((3L, false)), songs(audio) ==== List((2L, true))))
  }

  def musicAfterError: Result = withAudio(Set.empty) { (service, audio) =>
    service.startAt(0.0)
    play(service, audio, 0.0, 1.0)
    audio.break()
    play(service, audio, 1.0, CardTime.Duration)
    Result.all(
      List(
        songs(audio).map { case (_, plays) => plays } ==== List(false),
        service.hasMusic ==== false,
      )
    )
  }
}
