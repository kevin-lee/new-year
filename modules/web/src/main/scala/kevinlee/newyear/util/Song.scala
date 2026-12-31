package kevinlee.newyear.util

import org.scalajs.dom

import scala.scalajs.js
import scala.util.Try

/** The background music. The browser plays the file while it downloads it, because the whole song as an `AudioBuffer` takes
  * about 80 MB. Its sound goes through `gain`, because a page on an iPhone cannot change the volume of an audio element.
  */
final private[util] class Song(player: dom.HTMLAudioElement, gain: dom.GainNode, volume: Double) {

  // scalafix:off DisableSyntax.var
  /** Whether a card asked for the song. */
  private var wanted: Boolean = false
  // scalafix:on DisableSyntax.var

  /** Plays the song from its beginning. A browser accepts this only during a tap. */
  def start(): Unit = if (wanted) ()
  else {
    wanted = true
    player.currentTime = 0.0
    gain.gain.cancelScheduledValues(0.0)
    gain.gain.setValueAtTime(volume, gain.context.currentTime)
    play()
  }

  /** Whether the song really began. With a slow network, it needs some time after [[start]]. */
  def hasBegun: Boolean = wanted && player.currentTime > 0.0

  def isPlaying: Boolean = hasBegun && !player.paused && !player.ended && Option(player.error).isEmpty

  def pause(): Unit = if (wanted) player.pause() else ()

  /** A player that is over would start the song again. */
  def continue(): Unit = if (wanted && !player.ended) play() else ()

  /** Ends the song. Without the short fade, the end is a click. */
  def stop(): Unit = if (wanted) {
    wanted = false
    gain.gain.setTargetAtTime(0.0, gain.context.currentTime, 0.03)
    // The next card can start before the end of the fade.
    val _ = dom.window.setTimeout(() => if (wanted) () else player.pause(), 250)
  } else ()

  /** Ends the song at once, also when the audio is broken. */
  def cut(): Unit = {
    wanted = false
    val _ = Try(player.pause())
  }

  /** The browser refuses the start when the song pauses before it began, or with no network. Both are no error of the card. */
  private def play(): Unit = {
    val done: js.Function1[Any, Unit] = _ => ()
    val _ = player.asInstanceOf[js.Dynamic].play().`then`(done, done) // scalafix:ok DisableSyntax.asInstanceOf
  }
}

private[util] object Song {

  /** The browser downloads the song only after the tap, so a visitor who only makes a card does not load it. */
  def load(ac: dom.AudioContext, path: String, volume: Double): Song = {
    val player = new dom.Audio(path)
    val gain   = ac.createGain()
    player.preload = "metadata"
    ac.createMediaElementSource(player).connect(gain)
    gain.connect(ac.destination)
    new Song(player, gain, volume)
  }
}
