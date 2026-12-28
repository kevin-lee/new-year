package kevinlee.newyear.util

import hedgehog.*
import hedgehog.runner.*

import scala.scalajs.js
import scala.util.Try

/** Tests of [[SoundService]] in Node.js. Node.js has no `AudioContext`, so the tests set stubs on `globalThis` and remove
  * them at the end.
  *
  * [[SoundService]] keeps its `AudioContext`, so only the last test has one that the browser can make.
  */
object SoundServiceSpec extends Properties {

  override def tests: List[Test] = List(
    example("with no AudioContext, no function fails, and the recordings are not downloaded", missing),
    example("when the browser refuses the AudioContext, no function fails, and the tap tries again", refused),
    example("an error of a sound ends the sound until the next start of the card", brokenSound),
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
  private def wholeCard(): Result = Result.all(
    List(
      survives("load")(SoundService.load()),
      survives("unlock")(SoundService.unlock()),
      survives("startAt")(SoundService.startAt(0.0)),
      survives("advance")(SoundService.advance(0.0)),
      survives("pause")(SoundService.pause()),
      survives("continue")(SoundService.continue()),
      survives("stop")(SoundService.stop()),
    )
  )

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
    // A frozen object refuses the new value of `type`.
    val session = js.Dynamic.literal(value = js.Object.freeze(js.Object()), configurable = true)
    val _       = js.Dynamic.global.Object.defineProperty(global.navigator, "audioSession", session)
    val steps   = stepsOf(Some(broken)) {
      val _ = results.push(
        survives("load")(SoundService.load()),
        survives("unlock")(SoundService.unlock()),
        survives("startAt")(SoundService.startAt(0.0)),
        survives("the first advance")(SoundService.advance(0.0)),
        survives("the second advance")(SoundService.advance(0.0)),
        survives("the second startAt")(SoundService.startAt(0.0)),
        survives("the advance after it")(SoundService.advance(0.0)),
        survives("the third startAt")(SoundService.startAt(0.0)),
        survives("stop")(SoundService.stop()),
        survives("pause")(SoundService.pause()),
        survives("continue")(SoundService.continue()),
      )
    }
    val _       = js.special.delete(global.navigator, "audioSession")
    val card    = List("gain", "sound", "silence")
    Result.all(
      (steps ==== (List("context") ++ List
        .fill(4)("download") ++ List("resume") ++ card ++ card ++ List("gain", "silence", "resume"))) :: results.toList
    )
  }
}
