package kevinlee.newyear.util

import cats.syntax.all.*
import kevinlee.newyear.card.{CardSound, SoundPlan}
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.typedarray.ArrayBuffer
import scala.util.Try

/** Plays the sounds of the card.
  *
  * This is the imperative audio boundary. All sounds go through 1 `AudioContext`, and [[unlock]] starts it during the tap on
  * the rocket. A browser then allows all the later sounds, also on an iPhone. The site uses only the companion object, and
  * each test makes its own service.
  *
  * The card also plays with no sound, for example in a browser that blocks Web Audio. So no function here fails: an error goes
  * to the console, and the sound is off until the next [[startAt]].
  */
class SoundService private[util] () {

  /** The recordings. `static/public/assets/audio/sources.txt` tells where they come from. */
  private enum Recording(val file: String) {
    case Fireworks extends Recording("fireworks.mp3")
    case KoreanBell extends Recording("korean-bell.mp3")
    case BigBen extends Recording("big-ben.mp3")
    case Paper extends Recording("paper.mp3")

    /** The first 44 seconds of the song. It goes on for some seconds after the card. */
    case Music extends Recording("morning-hope.mp3")
  }

  /** The background music while it plays. [[volume]] makes it silent at the end of the card, and [[output]] stops it at once. */
  final private case class Music(source: dom.AudioBufferSourceNode, volume: dom.GainNode, output: dom.GainNode)

  /** The start and the length of each burst in the recording of the fireworks, in seconds. */
  private val BurstTakes: Vector[(Double, Double)] = Vector(
    (0.0, 2.1),
    (2.2, 2.1),
    (4.4, 2.1),
    (6.71, 1.95),
    (8.8, 2.1),
    (11.0, 2.1),
    (13.2, 2.1),
    (15.4, 1.75),
  )

  // scalafix:off DisableSyntax.var
  private var context: Option[dom.AudioContext]           = none
  private var output: Option[dom.GainNode]                = none
  private var music: Option[Music]                        = none
  private var noise: Option[dom.AudioBuffer]              = none
  private var recordings: Map[Recording, dom.AudioBuffer] = Map.empty
  private var scheduled: Double                           = 0.0
  // scalafix:on DisableSyntax.var

  /** How many seconds before its time a sound goes to the audio thread. */
  private val Ahead: Double = 0.25

  private val Volume: Double = 0.8

  /** The recording of Big Ben has its power where the speaker of a phone is the loudest. The Korean bell is so low that a
    * phone plays only a part of it. So Big Ben needs a much lower volume than the other recordings.
    */
  private val BigBenVolume: Double = 0.14

  /** The song is as loud as the recordings of the bells. With this volume, the bells stay louder also on a phone. */
  private val MusicVolume: Double = 0.18

  /** How many seconds the music needs to get silent after the card. */
  private val MusicFade: Double = 4.0

  /** Runs a part of the sound. When it fails, all sounds end, and there is no result. */
  private def attempt[A](sound: => A): Option[A] = Try(sound).fold(
    { error =>
      error.printStackTrace()
      (output.toList ++ music.map(_.output)).foreach(gain => Try(gain.disconnect()))
      output = none
      music = none
      none[A]
    },
    _.some,
  )

  /** Makes the audio and loads the files before the tap, because both take time. The audio stays silent until [[unlock]].
    * With no network, the generated sounds play in place of the recordings.
    */
  def load(): Unit = {
    val _ = attempt(started())
  }

  private def loadRecordings(ac: dom.AudioContext): Unit = Recording.values.foreach { recording =>
    dom
      .fetch("assets/audio/" + recording.file)
      .`then`[ArrayBuffer](response => response.arrayBuffer())
      .`then`[Unit](
        (data: ArrayBuffer) => decode(ac, recording, data),
        js.defined((_: Any) => ()),
      )
  }

  private def decode(ac: dom.AudioContext, recording: Recording, data: ArrayBuffer): Unit = {
    val done: js.Function1[dom.AudioBuffer, Unit] = buffer => recordings = recordings.updated(recording, buffer)
    val _ = ac.decodeAudioData(data).`then`[Unit](done, js.defined((_: Any) => ()))
  }

  /** The audio, or none when the browser has no Web Audio or refuses it. The next call then tries again. */
  private def started(): Option[dom.AudioContext] = context.orElse {
    attempt(new dom.AudioContext()).map { ac =>
      context = ac.some
      val _ = attempt(playInSilentMode())
      loadRecordings(ac)
      ac
    }
  }

  /** An iPhone with the silent switch on plays the sound too. Only some browsers know it. */
  private def playInSilentMode(): Unit = {
    val session = js.Dynamic.global.navigator.audioSession
    if (js.isUndefined(session)) () else session.updateDynamic("type")("playback")
  }

  /** Starts the audio. It must run during the tap itself, because a browser refuses the sound later. */
  def unlock(): Unit = {
    val _ = attempt(started().foreach(_.resume()))
  }

  /** Ends all sounds but the music, and starts again at `t` seconds of the card. So the visitor hears no break in the music
    * at Skip.
    */
  def startAt(t: Double): Unit = {
    stopSounds()
    val _ = attempt(context.foreach { ac =>
      val gain = ac.createGain()
      gain.gain.value = Volume
      gain.connect(ac.destination)
      output = gain.some
    })
    scheduled = t
  }

  /** Ends all sounds and the music. */
  def stop(): Unit = {
    stopSounds()
    val _ = attempt(music.foreach(playing => silence(playing.output)))
    music = none
  }

  private def stopSounds(): Unit = {
    val _ = attempt(output.foreach(silence))
    output = none
  }

  /** Without the short fade, the end of a sound is a click. */
  private def silence(gain: dom.GainNode): Unit = context.foreach { ac =>
    gain.gain.setTargetAtTime(0.0, ac.currentTime, 0.03)
    val _ = dom.window.setTimeout(() => gain.disconnect(), 250)
  }

  /** Gives the sounds that start soon to the audio thread. `t` is the time of the card now. */
  def advance(t: Double): Unit = {
    val _ = attempt(for {
      ac  <- context
      out <- output
    } {
      val until = t + Ahead
      if (music.isEmpty && until <= SoundPlan.FirstTune) startMusic(ac) else ()
      SoundPlan.all.filter(cue => cue.at >= scheduled && cue.at < until && isHeard(cue.sound)).foreach { cue =>
        play(new Instrument(ac, out), cue.sound, ac.currentTime + math.max(0.0, cue.at - t))
      }
      scheduled = math.max(scheduled, until)
    })
  }

  /** The tune of the sunrise is in place of the music, for example with no network. */
  private def isHeard(sound: CardSound): Boolean = music.isEmpty || !sound.isTune

  /** Plays the song from its beginning, when it is there. With a slow network, a later frame starts it. */
  private def startMusic(ac: dom.AudioContext): Unit = recordings.get(Recording.Music).foreach { buffer =>
    val source = ac.createBufferSource()
    val volume = ac.createGain()
    val out    = ac.createGain()
    source.buffer = buffer
    volume.gain.setValueAtTime(MusicVolume, ac.currentTime)
    source.connect(volume)
    volume.connect(out)
    out.connect(ac.destination)
    source.start(ac.currentTime)
    music = Music(source, volume, out).some
  }

  private def endMusic(at: Double): Unit = music.foreach { playing =>
    playing.volume.gain.setValueAtTime(MusicVolume, at)
    playing.volume.gain.linearRampToValueAtTime(0.0, at + MusicFade)
    playing.source.stop(at + MusicFade)
  }

  /** The page is hidden, so the card waits. */
  def pause(): Unit = {
    val _ = attempt(context.foreach(_.suspend()))
  }

  def continue(): Unit = {
    val _ = attempt(context.foreach(_.resume()))
  }

  // --- the sounds ------------------------------------------------------------------------------------------

  private def noiseOf(ac: dom.AudioContext): dom.AudioBuffer = noise.getOrElse {
    val length = (ac.sampleRate * 2.0).toInt
    val buffer = ac.createBuffer(1, length, ac.sampleRate.toInt)
    val data   = buffer.getChannelData(0)
    (0 until length).foreach(i => data(i) = (js.Math.random() * 2.0 - 1.0).toFloat)
    noise = buffer.some
    buffer
  }

  /** What makes a sound at a time of the audio clock. */
  final private class Instrument(ac: dom.AudioContext, out: dom.GainNode) {

    /** A volume that goes up in `attack` seconds and down in `decay` seconds. */
    private def envelope(at: Double, volume: Double, attack: Double, decay: Double): dom.GainNode = {
      val node = ac.createGain()
      node.gain.setValueAtTime(0.0001, at)
      node.gain.linearRampToValueAtTime(volume, at + attack)
      node.gain.exponentialRampToValueAtTime(0.0001, at + attack + decay)
      node.connect(out)
      node
    }

    def tone(
      at: Double,
      from: Double,
      to: Double,
      volume: Double,
      attack: Double,
      decay: Double,
      wave: String
    ): Unit = {
      val oscillator = ac.createOscillator()
      oscillator.`type` = wave
      oscillator.frequency.setValueAtTime(from, at)
      if (to =!= from) oscillator.frequency.exponentialRampToValueAtTime(to, at + decay) else ()
      oscillator.connect(envelope(at, volume, attack, decay))
      oscillator.start(at)
      oscillator.stop(at + attack + decay + 0.05)
    }

    def rush(
      at: Double,
      decay: Double,
      volume: Double,
      filter: String,
      from: Double,
      to: Double,
      sharp: Double,
      attack: Double,
    ): Unit = {
      val source = ac.createBufferSource()
      val shape  = ac.createBiquadFilter()
      source.buffer = noiseOf(ac)
      source.loop = true
      shape.`type` = filter
      shape.Q.value = sharp
      shape.frequency.setValueAtTime(from, at)
      shape.frequency.exponentialRampToValueAtTime(to, at + decay)
      source.connect(shape)
      shape.connect(envelope(at, volume, attack, decay))
      source.start(at, js.Math.random())
      source.stop(at + attack + decay + 0.05)
    }

    /** A bell: tones with a frequency, a volume and a length. */
    def bell(at: Double, volume: Double, parts: List[(Double, Double, Double)]): Unit =
      parts.foreach { case (f, k, decay) => tone(at, f, f, volume * k, 0.006, decay, "sine") }

    /** A part of a recording, which goes out at the end. */
    def recording(buffer: dom.AudioBuffer, at: Double, from: Double, length: Double, volume: Double): Unit = {
      val source = ac.createBufferSource()
      val node   = ac.createGain()
      source.buffer = buffer
      node.gain.setValueAtTime(volume, at)
      node.gain.setValueAtTime(volume, at + length * 0.55)
      node.gain.exponentialRampToValueAtTime(0.0001, at + length)
      source.connect(node)
      node.connect(out)
      source.start(at, from, length)
    }
  }

  private def random(): Double = js.Math.random()

  private def play(i: Instrument, sound: CardSound, at: Double): Unit = sound match {
    case CardSound.Fuse => i.rush(at, 0.6, 0.12, "highpass", 3500, 6000, 0.7, 0.01)
    case CardSound.Rocket =>
      i.tone(at, 500, 1900, 0.05, 0.2, 1.9, "sine")
      i.rush(at, 1.9, 0.08, "bandpass", 900, 3000, 2, 0.2)
    case CardSound.Burst(size, take) => burst(i, at, size, take)
    case CardSound.SeoulPad =>
      List(196.0, 293.7, 440.0).foreach(f => i.tone(at, f, f, 0.035, 2.8, 8, "triangle"))
    case CardSound.KoreanBell =>
      recordings
        .get(Recording.KoreanBell)
        .fold(generatedKoreanBell(i, at))(buffer => i.recording(buffer, at, 0.0, buffer.duration, 0.75))
    case CardSound.Tick(even) => i.rush(at, 0.03, 0.16, "bandpass", if (even) 3200 else 2600, 2400, 6, 0.01)
    case CardSound.BigBen =>
      recordings
        .get(Recording.BigBen)
        .fold(
          i.bell(
            at,
            0.26,
            List(
              (165, 0.7, 7),
              (330, 1.0, 6.5),
              (392, 0.6, 5),
              (495, 0.4, 4.4),
              (660, 0.5, 4),
              (882, 0.28, 2.6),
              (1110, 0.18, 1.8),
            ),
          )
        )(buffer => i.recording(buffer, at, 0.0, buffer.duration, BigBenVolume))
    case CardSound.Tear =>
      recordings
        .get(Recording.Paper)
        .fold(
          (0 until 14).foreach { n =>
            i.rush(at + n * 0.03, 0.06, 0.1 + 0.08 * random(), "bandpass", 2600.0 + random() * 2600.0, 3400, 1.2, 0.01)
          }
        )(buffer => i.recording(buffer, at, 0.0, buffer.duration, 0.8))
    case CardSound.Pen => i.rush(at, 0.65, 0.05, "bandpass", 3200, 2400, 3, 0.1)
    case CardSound.Wave => i.rush(at, 3.6, 0.1, "lowpass", 380, 900, 0.5, 1.7)
    case CardSound.Chord(tones) =>
      tones.foreach { f =>
        i.tone(at, f, f, 0.05, 1.3, 5.8, "triangle")
        i.tone(at, f * 1.004, f * 1.004, 0.03, 1.5, 5.8, "sine")
      }
    case CardSound.Note(f) => i.tone(at, f, f, 0.065, 0.01, 2.6, "sine")
    case CardSound.MusicEnd => endMusic(at)
  }

  private def generatedKoreanBell(i: Instrument, at: Double): Unit = {
    i.rush(at, 0.12, 0.3, "lowpass", 700, 200, 0.7, 0.01)
    // 2 tones that are almost the same make the slow beat of a Korean bell.
    i.bell(
      at,
      0.36,
      List(
        (64, 1.0, 9),
        (168, 0.8, 8),
        (169.7, 0.45, 8),
        (281, 0.3, 5),
        (360, 0.35, 5),
        (477, 0.2, 3.4),
        (642, 0.12, 2.2),
      ),
    )
  }

  private def burst(i: Instrument, at: Double, size: Double, take: Int): Unit = {
    // The low part of a burst, which a recording from far away does not have.
    i.tone(at, 95, 38, 0.4 * size, 0.004, 0.7, "sine")
    (recordings.get(Recording.Fireworks), BurstTakes.lift(take % BurstTakes.length)) match {
      case (Some(buffer), Some((from, length))) => i.recording(buffer, at, from, length, 0.8 * size)
      case _ =>
        i.rush(at, 1.1, 0.38 * size, "lowpass", 1400, 70, 0.7, 0.01)
        (0 until 14).foreach(_ => i.rush(at + 0.45 + random() * 1.2, 0.03, 0.05, "highpass", 4000, 4000, 0.7, 0.01))
    }
  }
}

/** The sounds of the site. */
object SoundService extends SoundService
