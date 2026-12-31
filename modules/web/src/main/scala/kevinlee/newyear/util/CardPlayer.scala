package kevinlee.newyear.util

import cats.Eq
import cats.derived.*
import cats.effect.IO
import cats.syntax.all.*
import kevinlee.newyear.app.CardMoment
import kevinlee.newyear.card.CardTime
import kevinlee.newyear.paint.{CardContent, CardPainter, Effort, RocketPlace}
import kevinlee.newyear.sheet.{FrameStep, Pace}
import kevinlee.newyear.view.Ids
import org.scalajs.dom

import scala.concurrent.duration.*
import scala.scalajs.js
import scala.util.Try

/** The clock of the card. For each frame of the browser, it draws the picture of this moment and starts the sounds of this
  * moment. The time of the card stops while the page is hidden.
  *
  * This object is the imperative boundary of the animation. The application hears about each new [[CardMoment]] with the
  * event [[CardPlayer.Moved]] on the document.
  *
  * The browser can take the graphics memory of the page away, for example while a phone shows another app. The card then waits
  * for it and continues from the same moment. When the memory does not come back, the application hears [[CardPlayer.Failed]]. It
  * also hears it when the drawing fails.
  *
  * It also moves for a visitor who asked the device for less motion, because the visitor starts it with a tap and can skip it.
  */
object CardPlayer {

  /** The event on the document when [[moment]] changes. */
  val Moved: String = "new-year-moved"

  /** The event on the document when the drawing failed, or the browser took the picture away and does not give it back. */
  val Failed: String = "new-year-failed"

  /** The attribute of the button that starts the card. */
  val StartAttribute: String = "data-card-start"

  /** The page is ready after this many frames in time, one after the other. */
  private val QuickFrames: Int = 5

  /** A frame that needs more seconds than this is late. */
  private val QuickStep: Double = 0.06

  /** With a slow network, the page shows after this time also with no fonts. They come later. */
  private val LongestFonts: FiniteDuration = 5.seconds

  /** With a slow phone, the page shows after this time also when its frames come late. */
  private val LongestStart: FiniteDuration = 3.seconds

  /** A visitor who looks at the page waits so long for a lost picture. After that, the page shows the message as a text. */
  private val LongestLoss: FiniteDuration = 3.seconds

  private enum Picture {

    /** There is no canvas yet, or the browser cannot draw the card. */
    case Missing
    case Ready(painter: CardPainter)

    /** The browser took the WebGL context away, and can give it back. */
    case Lost
  }

  private enum Clock derives Eq {
    case Waiting
    case Running(t: Double)

    /** The whole message is there. The sea and the clouds still move. */
    case Over
  }

  // scalafix:off DisableSyntax.var
  private var picture: Picture             = Picture.Missing
  private var content: Option[CardContent] = none
  private var clock: Clock                 = Clock.Waiting
  private var ambient: Double              = 0.0
  private var last: Double                 = 0.0

  /** Whether the card started, or the visitor came back to the page, and no frame showed it yet. The time before that frame
    * does not count.
    */
  private var fresh: Boolean              = false
  private var rocket: Option[RocketPlace] = none

  /** How well the device keeps up. A slow phone gets a less sharp picture. */
  private var pace: Pace        = Pace.Start
  private var shown: CardMoment = CardMoment.Start

  /** Whether the fonts for the content are there. */
  private var hasFonts: Boolean = false

  /** How many of the last frames came in time, one after the other. */
  private var quick: Int = 0

  /** Whether [[run]] started the frames. A picture that comes back then starts them again. */
  private var running: Boolean = false

  /** The next frame of the browser. */
  private var nextFrame: Option[Int] = none

  /** The timer that ends the wait for a lost picture. */
  private var giveUpTimer: Option[Int] = none
  // scalafix:on DisableSyntax.var

  /** What the card shows now. */
  def moment: CardMoment = shown

  private def painter: Option[CardPainter] = picture match {
    case Picture.Ready(painter) => painter.some
    case Picture.Missing | Picture.Lost => none[CardPainter]
  }

  private def timeOf(now: Clock): Double = now match {
    case Clock.Waiting => 0.0
    case Clock.Running(t) => t
    case Clock.Over => CardTime.Duration
  }

  private def canvas(id: String): Option[dom.HTMLCanvasElement] = Option(dom.document.getElementById(id)).collect {
    case found: dom.HTMLCanvasElement => found
  }

  /** Makes the painter for the canvas on the page, and listens to the browser. */
  val mount: IO[Unit] = {
    for {
      _      <- Browser.awaitElement(Ids.Picture)
      target <- IO.fromOption(canvas(Ids.Picture))(new NoSuchElementException("The page has no canvas"))
      made   <- IO(CardPainter.make(target).map(listen(target, _)))
      _      <- IO.fromEither(made.leftMap(new IllegalStateException(_)))
    } yield ()
  }.onError(_ => IO { picture = Picture.Missing })

  private def listen(target: dom.HTMLCanvasElement, painter: CardPainter): Unit = {
    picture = Picture.Ready(painter)
    fit(target)
    val resized: js.Function1[dom.Event, Unit]  = _ => attempt(fit(target))(())
    dom.window.addEventListener("resize", resized)
    val hidden: js.Function1[dom.Event, Unit]   = _ => {
      // A hidden page gets no frames. It is set for both changes, because the browser can still draw a frame between them.
      fresh = true
      if (dom.document.hidden) SoundService.pause()
      else {
        continueSound()
        ScreenLight.again()
      }
      waitForPicture()
    }
    dom.document.addEventListener("visibilitychange", hidden)
    val lost: js.Function1[dom.Event, Unit]     = { event =>
      // Without this, the browser never gives the context back.
      event.preventDefault()
      losePicture()
    }
    target.addEventListener("webglcontextlost", lost)
    val restored: js.Function1[dom.Event, Unit] = _ => attempt(restorePicture(target))(())
    target.addEventListener("webglcontextrestored", restored)
    SoundService.load()
  }

  /** The sound waits while the page is hidden, and while there is no picture. */
  private def continueSound(): Unit =
    if (painter.isDefined && !dom.document.hidden && clock =!= Clock.Waiting) SoundService.continue() else ()

  /** The card stops at this moment. */
  private def losePicture(): Unit = picture match {
    case Picture.Ready(_) =>
      picture = Picture.Lost
      nextFrame.foreach(dom.window.cancelAnimationFrame)
      nextFrame = none
      SoundService.pause()
      waitForPicture()
    case Picture.Missing | Picture.Lost => ()
  }

  /** The time to wait for a lost picture runs only while the visitor looks at the page. */
  private def waitForPicture(): Unit = {
    giveUpTimer.foreach(dom.window.clearTimeout)
    giveUpTimer = picture match {
      case Picture.Lost if !dom.document.hidden =>
        dom.window.setTimeout(() => giveUp(), LongestLoss.toMillis.toDouble).some
      case Picture.Lost | Picture.Missing | Picture.Ready(_) => none[Int]
    }
  }

  /** The application then shows the letter, and stops the card with [[reset]]. */
  private def giveUp(): Unit = {
    picture = Picture.Missing
    waitForPicture()
    val _ = dom.document.dispatchEvent(new dom.Event(Failed))
  }

  /** Runs a part of the drawing. When it fails, the card ends, and the result is `failed`. */
  private def attempt[A](draw: => A)(failed: => A): A = Try(draw).fold(
    { error =>
      error.printStackTrace()
      losePainter()
      failed
    },
    identity,
  )

  /** The same drawing would fail again, so there is no second try. Only an error of a lost context is different, because the
    * browser can give the context back.
    */
  private def losePainter(): Unit = picture match {
    case Picture.Ready(painter) => if (painter.isLost) losePicture() else giveUp()
    case Picture.Missing | Picture.Lost => ()
  }

  /** The old textures and shaders are gone, so this makes a new painter. */
  private def restorePicture(target: dom.HTMLCanvasElement): Unit = picture match {
    case Picture.Lost =>
      CardPainter
        .make(target)
        .fold(
          _ => giveUp(),
          { made =>
            picture = Picture.Ready(made)
            waitForPicture()
            fit(target)
            if (running) {
              if (content.exists(_.card.isDefined)) prepareAll(made) else ()
              startFrames()
            } else ()
            continueSound()
          },
        )
    case Picture.Missing | Picture.Ready(_) => ()
  }

  @scala.annotation.tailrec
  private def prepareAll(painter: CardPainter): Unit = if (painter.prepare()) () else prepareAll(painter)

  /** Draws the first picture and then all the next ones. */
  private val run: IO[Unit] = IO {
    running = true
    startFrames()
  }

  /** The first frame draws all sheets, so it is slow. Its time does not count. */
  private def startFrames(): Unit = if (painter.isDefined) {
    fresh = true
    frame(dom.window.performance.now())
    fresh = true
  } else ()

  private def fit(target: dom.HTMLCanvasElement): Unit = {
    val width  = target.clientWidth.toDouble
    val height = target.clientHeight.toDouble
    if (width > 0.0 && height > 0.0)
      painter.foreach(_.resize(width, height, dom.window.devicePixelRatio, pace.share))
    else ()
  }

  def show(next: CardContent): IO[Unit] = IO {
    content = next.some
    hasFonts = false
    painter.foreach(_.forget())
  }

  /** A font for the texts arrived. */
  val fontsReady: IO[Unit] = IO {
    hasFonts = true
    painter.foreach(_.forget())
  }

  /** Makes the postcards of the calendar one after the other. With `pause`, the page can answer the visitor between them. */
  private def makePostcards(pause: FiniteDuration): IO[Unit] =
    IO.sleep(pause) *> IO(attempt(painter.forall(_.prepare()))(true))
      .flatMap(done => if (done) IO.unit else makePostcards(pause))

  /** Starts the picture behind the loading screen, and waits until the page can answer a tap at once: the fonts are there,
    * and the last frames came in time. For a card, the postcards are ready too. With no picture, there is nothing to wait for.
    */
  val getReady: IO[Unit] = IO(picture).flatMap {
    case Picture.Ready(_) | Picture.Lost =>
      for {
        _     <- waitFor(hasFonts).timeoutTo(LongestFonts, IO.unit)
        whole <- IO(content.exists(_.card.isDefined))
        _     <- if (whole) makePostcards(0.millis) else IO.unit
        _     <- run
        _     <- waitFor(quick >= QuickFrames).timeoutTo(LongestStart, IO.unit)
      } yield ()
    case Picture.Missing => IO.unit
  }

  /** The form does not need the postcards, so they come after it. */
  val getRestReady: IO[Unit] = makePostcards(400.millis)

  private def waitFor(ready: => Boolean): IO[Unit] =
    IO(ready).flatMap(done => if (done) IO.unit else IO.sleep(30.millis) *> waitFor(ready))

  private def startAt(t: Double): Unit = {
    clock = Clock.Running(t)
    fresh = true
    SoundService.startAt(t)
  }

  val start: IO[Unit] = IO(startAt(0.0))

  val skip: IO[Unit] = IO(startAt(CardTime.Dawn))

  val reset: IO[Unit] = IO {
    clock = Clock.Waiting
    SoundService.stop()
    ScreenLight.release()
  }

  private val onFrame: js.Function1[Double, Unit] = now => frame(now)

  private def frame(now: Double): Unit = attempt(drawFrame(now))(())

  private def drawFrame(now: Double): Unit = {
    val step = if (fresh) 0.0 else FrameStep.between(last, now)
    last = now
    fresh = false
    quick = if (step < QuickStep) quick + 1 else 0
    ambient = ambient + step
    clock = clock match {
      case Clock.Running(t) if t + step >= CardTime.Duration => Clock.Over
      case Clock.Running(t) => Clock.Running(t + step)
      case Clock.Waiting | Clock.Over => clock
    }
    clock match {
      case Clock.Running(_) if step > 0.0 =>
        val before = pace.share
        pace = pace.next(step)
        if (pace.share < before) canvas(Ids.Picture).foreach(fit) else ()
      case Clock.Running(_) | Clock.Waiting | Clock.Over => ()
    }
    val t    = timeOf(clock)
    clock match {
      case Clock.Running(_) => SoundService.advance(t)
      // A phone that turns its screen off hides the page, and the music would stop. So the screen stays on for the song.
      case Clock.Over => if (SoundService.hasMusic) () else ScreenLight.release()
      case Clock.Waiting => ()
    }
    for {
      p <- painter
      c <- content
    } rocket = p.draw(t, ambient, c, Effort.Smooth)
    rocket.foreach(placeButton)
    tell(clock match {
      case Clock.Waiting => CardMoment.Start
      case Clock.Running(_) | Clock.Over => CardMoment.at(t)
    })
    nextFrame = dom.window.requestAnimationFrame(onFrame).some
  }

  /** The button is on the rocket, which moves with the waves. */
  private def placeButton(place: RocketPlace): Unit = dom.document.getElementById(Ids.Rocket) match {
    case button: dom.HTMLElement =>
      button.style.left = s"${place.x}px"
      button.style.top = s"${place.y}px"
      button.style.setProperty("--r", s"${math.max(30.0, place.radius)}px")
    case _ => ()
  }

  private def tell(next: CardMoment): Unit =
    if (next === shown) ()
    else {
      shown = next
      val _ = dom.document.dispatchEvent(new dom.Event(Moved))
    }

  private val onClick: js.Function1[dom.MouseEvent, Unit] = _.target match {
    case element: dom.Element if Option(element.closest("[" + StartAttribute + "]")).isDefined =>
      SoundService.unlock()
      ScreenLight.keep()
    case _ => ()
  }

  /** Safari on an iPhone can take the first tap on a thing that moves as a look and not as a click, and the rocket moves with
    * the waves. So the end of the touch itself is the click.
    */
  private val onTouch: js.Function1[dom.TouchEvent, Unit] = event =>
    if (event.changedTouches.length === 1 && event.touches.length === 0) {
      val touch                                          = event.changedTouches(0)
      def starter(target: Any): Option[dom.html.Element] = target match {
        case element: dom.Element =>
          Option(element.closest("[" + StartAttribute + "]")).collect { case found: dom.html.Element => found }
        case _ => none[dom.html.Element]
      }
      for {
        first <- starter(event.target)
        // The finger can leave the rocket before the end of the touch.
        _     <- starter(dom.document.elementFromPoint(touch.clientX, touch.clientY))
      } {
        event.preventDefault()
        first.click()
      }
    } else ()

  /** Adds the listener that starts the sound and keeps the screen on during the tap itself. The application hears about the
    * tap a bit later, and then an iPhone can refuse both.
    */
  def install(): Unit = {
    dom.document.addEventListener("click", onClick, useCapture = true)
    dom
      .document
      .addEventListener(
        "touchend",
        onTouch,
        js.Dynamic.literal(passive = false).asInstanceOf[dom.EventListenerOptions]
      ) // scalafix:ok DisableSyntax.asInstanceOf
  }
}
