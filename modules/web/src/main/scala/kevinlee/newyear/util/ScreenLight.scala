package kevinlee.newyear.util

import cats.syntax.all.*

import scala.scalajs.js
import scala.util.Try

/** Keeps the screen on while the card plays, and then until the end of the background music. Nobody touches the phone in this
  * time, so without this, the phone dims the screen or turns it off, and the music stops.
  *
  * It uses the Screen Wake Lock of the browser, which exists only on a page with HTTPS or on `localhost`. Without it, or when
  * the browser refuses it, for example with a low battery, the card plays as before.
  */
object ScreenLight {

  // scalafix:off DisableSyntax.var
  private var wanted: Boolean          = false
  private var asking: Boolean          = false
  private var held: Option[js.Dynamic] = none
  // scalafix:on DisableSyntax.var

  /** Keeps the screen on until [[release]]. An iPhone accepts the first request only during a tap. */
  def keep(): Unit = {
    wanted = true
    ask()
  }

  /** The browser ends the lock when the page is hidden, so the page asks again when it is back. */
  def again(): Unit = ask()

  /** The phone can dim the screen again. */
  def release(): Unit = {
    wanted = false
    held.foreach(free)
    held = none
  }

  private def free(lock: js.Dynamic): Unit = {
    val _ = Try(lock.release())
  }

  private def ask(): Unit = {
    val lock = js.Dynamic.global.navigator.wakeLock
    if (!wanted || asking || held.isDefined || js.isUndefined(lock)) ()
    else {
      asking = true
      val accepted: js.Function1[js.Dynamic, Unit] = { got =>
        asking = false
        // The card can be over before the browser answers.
        if (wanted) {
          held = got.some
          val gone: js.Function1[js.Any, Unit] = _ => held = none
          val _                                = got.addEventListener("release", gone)
        } else free(got)
      }
      val refused: js.Function1[js.Any, Unit]      = _ => asking = false
      Try(lock.request("screen").`then`(accepted, refused)).fold(_ => asking = false, _ => ())
    }
  }
}
