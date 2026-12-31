package kevinlee.newyear.util

import cats.syntax.all.*

import scala.scalajs.js
import scala.scalajs.js.typedarray.Float32Array

/** A Web Audio for tests. It makes no sound, and it remembers what plays. Each file is there at once, but the files in
  * `held` arrive only with [[release]].
  */
final class FakeAudio(held: Set[String]) {
  import FakeAudio.*

  private val global: js.Dynamic         = js.Dynamic.global.globalThis
  private val fetchBefore: js.Dynamic    = global.fetch
  private val late: js.Array[() => Unit] = js.Array()
  private val context: Context           = new Context
  private val players: js.Array[Player]  = js.Array()

  def install(): Unit = {
    val constructor: js.ThisFunction0[js.Any, js.Any]            = _ => context
    val fetch: js.Function1[String, js.Any]                      = { path =>
      val file   = path.split('/').lastOption.getOrElse(path)
      val reply  = new Reply
      val arrive = () => reply.arrive(new Response(file))
      if (held.contains(file)) {
        val _ = late.push(arrive)
      } else arrive()
      reply
    }
    val player: js.ThisFunction1[js.Any, String, js.Any]         = { (_, path) =>
      val file = path.split('/').lastOption.getOrElse(path)
      val made = new Player(file)
      made.hasData = !held.contains(file)
      val _    = late.push(() => made.hasData = true)
      val _    = players.push(made)
      made
    }
    // No test waits for a timer, so it is over at once.
    val setTimeout: js.Function2[js.Function0[Any], Double, Int] = { (run, _) =>
      val _ = run()
      0
    }
    global.updateDynamic("AudioContext")(constructor)
    global.updateDynamic("Audio")(player)
    global.updateDynamic("fetch")(fetch)
    global.updateDynamic("window")(js.Dynamic.literal(setTimeout = setTimeout))
  }

  def remove(): Unit = {
    global.updateDynamic("fetch")(fetchBefore)
    val _ = js.special.delete(global, "AudioContext")
    val _ = js.special.delete(global, "Audio")
    val _ = js.special.delete(global, "window")
  }

  /** The files in `held` arrive. */
  def release(): Unit = late.foreach(arrive => arrive())

  /** `seconds` go by. */
  def passes(seconds: Double): Unit = {
    context.currentTime = context.currentTime + seconds
    players.foreach(_.passes(seconds))
  }

  /** From now on, each sound from a recording or from noise fails. */
  def break(): Unit = context.isBroken = true

  /** The sources that play the recording `file`. */
  def sourcesOf(file: String): List[Source] = context.sources.toList.filter(_.buffer.exists(_.file === file))

  /** The players that stream the file `file`. */
  def playersOf(file: String): List[Player] = players.toList.filter(_.file === file)

  /** What the player sends its sound through. */
  def streamOf(player: Player): List[Node] = context.streams.toList.filter(_.player eq player)

  /** The first frequency of each oscillator. */
  def tones: List[Double] = context.oscillators.toList.flatMap(_.frequency.changes.headOption).map(_.value)

  /** The volumes in front of the speaker, in the order in which they were made. */
  def outputs: List[Node] = context.gains.toList.filter(_.next.contains(context.destination))
}

/** The parts of the Web Audio. JavaScript ignores the arguments that a function here does not have. */
object FakeAudio {

  final case class Change(value: Double, at: Double)

  // scalafix:off DisableSyntax.var
  /** A volume or a frequency. */
  final class Param extends js.Object {
    var value: Double             = 1.0
    val changes: js.Array[Change] = js.Array()

    def setValueAtTime(value: Double, at: Double): Unit               = {
      val _ = changes.push(Change(value, at))
    }
    def linearRampToValueAtTime(value: Double, at: Double): Unit      = setValueAtTime(value, at)
    def exponentialRampToValueAtTime(value: Double, at: Double): Unit = setValueAtTime(value, at)
    def setTargetAtTime(value: Double, at: Double): Unit              = setValueAtTime(value, at)
    def cancelScheduledValues(): Unit                                 = ()
  }

  class Node extends js.Object {
    var next: js.UndefOr[Node] = js.undefined

    /** Whether it no longer sends its sound to [[next]]. */
    var isCut: Boolean = false

    /** The last node before the speaker. */
    def output: Node = next.filter(_.next.isDefined).fold(this)(_.output)

    def connect(to: Node): Unit = next = to
    def disconnect(): Unit      = isCut = true
  }

  final class Gain(val context: Context) extends Node {
    val gain: Param = new Param
  }

  final class Filter extends Node {
    val Q: Param         = new Param
    val frequency: Param = new Param
  }

  final class Oscillator extends Node {
    val frequency: Param        = new Param
    def start(at: Double): Unit = ()
    def stop(at: Double): Unit  = ()
  }

  final class Source extends Node {
    var buffer: js.UndefOr[Buffer] = js.undefined
    val starts: js.Array[Double]   = js.Array()
    val stops: js.Array[Double]    = js.Array()

    def start(at: Double): Unit = {
      val _ = starts.push(at)
    }
    def stop(at: Double): Unit  = {
      val _ = stops.push(at)
    }
  }

  /** An audio element, which plays a file while it downloads it. */
  final class Player(val file: String) extends js.Object {
    var preload: String     = "auto"
    var currentTime: Double = 0.0
    var paused: Boolean     = true
    var ended: Boolean      = false
    var hasData: Boolean    = true
    val error: js.Any       = null // scalafix:ok DisableSyntax.null
    val duration: Double    = 200.0

    def play(): js.Promise[Unit] = {
      // A player that is over starts again.
      if (ended) currentTime = 0.0 else ()
      ended = false
      paused = false
      js.Promise.resolve[Unit](())
    }
    def pause(): Unit            = paused = true

    def passes(seconds: Double): Unit = if (paused || ended || !hasData) ()
    else {
      currentTime = math.min(duration, currentTime + seconds)
      ended = currentTime >= duration
    }
  }

  final class Stream(val player: Player) extends Node

  final class Buffer(val file: String) extends js.Object {
    val duration: Double               = 5.0
    def getChannelData(): Float32Array = new Float32Array(1)
  }

  final class Context extends js.Object {
    var currentTime: Double               = 0.0
    var isBroken: Boolean                 = false
    val sampleRate: Double                = 100.0
    val destination: Node                 = new Node
    val gains: js.Array[Gain]             = js.Array()
    val oscillators: js.Array[Oscillator] = js.Array()
    val sources: js.Array[Source]         = js.Array()
    val streams: js.Array[Stream]         = js.Array()

    private def kept[A](all: js.Array[A], made: A): A = {
      val _ = all.push(made)
      made
    }

    def resume(): Unit                 = ()
    def suspend(): Unit                = ()
    def createGain(): Gain             = kept(gains, new Gain(this))
    def createBiquadFilter(): Filter   = new Filter
    def createOscillator(): Oscillator = kept(oscillators, new Oscillator)
    def createBufferSource(): Source   = if (isBroken) sys.error("no sound") else kept(sources, new Source)
    def createMediaElementSource(player: Player): Stream = kept(streams, new Stream(player))
    def createBuffer(): Buffer                           = new Buffer("noise")
    def decodeAudioData(file: String): Reply             = {
      val reply = new Reply
      reply.arrive(new Buffer(file))
      reply
    }
  }

  final class Response(file: String) extends js.Object {

    /** The bytes of the file are its name. */
    def arrayBuffer(): String = file
  }

  /** A promise that is over in the moment when its value arrives, so a test does not wait. */
  final class Reply extends js.Object {
    private var value: Option[Any]               = none
    private val listeners: js.Array[Any => Unit] = js.Array()

    def arrive(result: Any): Unit = {
      value = result.some
      listeners.foreach(listener => listener(result))
    }

    private def whenHere(listener: Any => Unit): Unit = {
      val _ = listeners.push(listener)
      value.foreach(listener)
    }

    def `then`(change: js.Function1[Any, Any]): Reply = {
      val after = new Reply
      whenHere { result =>
        change(result) match {
          case inner: Reply => inner.whenHere(after.arrive)
          case plain => after.arrive(plain)
        }
      }
      after
    }
  }
  // scalafix:on DisableSyntax.var
}
