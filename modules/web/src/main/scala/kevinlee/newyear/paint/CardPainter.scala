package kevinlee.newyear.paint

import cats.syntax.all.*
import kevinlee.newyear.card.CardTime
import kevinlee.newyear.card.Color.hex
import kevinlee.newyear.card.Ease.*
import org.scalajs.dom

/** The places of the journey, drawn with 1 pen. */
final private[paint] class Journey(pen: Pen) {
  private val light: Light = new Light(pen)

  val sydney: Sydney   = new Sydney(pen, light)
  val seoul: Seoul     = new Seoul(pen)
  val london: London   = new London(pen)
  val sunrise: Sunrise = new Sunrise(pen, light)
}

/** Draws the card. A picture depends only on its moment, on the time of the small movements such as the waves (`amb`), on the
  * content and on the size. With [[Effort.Smooth]], some slow movements are a bit late.
  */
final class CardPainter private (stage: Stage) {

  private val pen: Pen         = new Pen(stage, KoreanFlag.picture(720.0))
  private val journey: Journey = new Journey(pen)

  import journey.*

  // scalafix:off DisableSyntax.var
  private var calendar: Option[CalendarPage] = none
  private var postcards: Option[Postcards]   = none
  // scalafix:on DisableSyntax.var

  private def postcardsNow: Postcards = postcards.getOrElse {
    val made = Postcards.start()
    postcards = made.some
    made
  }

  private def calendarNow: CalendarPage = calendar.getOrElse {
    val made = new CalendarPage(pen, postcardsNow.all())
    calendar = made.some
    made
  }

  /** Whether the browser took the WebGL context of the picture away. */
  def isLost: Boolean = stage.isLost

  /** `share` is the part of the full sharpness, for a slow device. */
  def resize(width: Double, height: Double, density: Double, share: Double): Unit =
    pen.resize(width, height, density, share)

  /** Forgets the sheets with a text of the content, after a change of the content or when a font arrived. The other sheets
    * stay, because they are the same in each card.
    */
  def forget(): Unit = {
    sunrise.forget()
    pen.forget(key => key.startsWith("calendar ") || key.startsWith("sunrise "))
  }

  /** Makes 1 postcard, because each one takes the time of some frames. It gives `true` when all of them are there. */
  def prepare(): Boolean = postcardsNow.next()

  /** London opens in a circle around the clock. `k` goes from 0 to 1. */
  private def openLondon(t: Double, amb: Double, k: Double): Unit = {
    import pen.{H, W}
    val v = london.camera(0.03 * seg(t, CardTime.Iris, CardTime.Dive))
    val x = lerp(W / 2.0, v.x(14), k)
    val y = lerp(H / 2.0, v.y(-57), k)
    val r = lerp(math.hypot(W, H) * 0.56, v.scale * 5.9, k)
    pen.around(x, y, r, ease(seg(t, CardTime.London - 0.5, CardTime.London)))(london.draw(t, amb))
    pen.shapes(_.ring(x, y, r, 6.0 * math.max(1.0, H / 720.0), 0, 0, hex("#ffc66e"), 1))
  }

  /** The circle of the calendar goes to the sea and becomes the sun. */
  private def fallingCircle(t: Double): Unit = {
    val sun = sunrise.sunAt(t)
    pen.above(sunrise.horizon + 2.0)(
      pen.shapes(_.ring(sun.x, sun.y, sun.radius, 2.8 * CalendarPlace.of(pen.W, pen.H).scale, 0, 0, hex("#ff7a2c"), 1))
    )
  }

  /** The scene that comes soon, so that its sheets are ready when it starts. */
  private def drawNext(t: Double, amb: Double, content: CardContent): Unit =
    if (t < CardTime.Seoul) pen.inScene("seoul ")(seoul.draw(CardTime.Seoul, amb))
    else if (t > CardTime.Close && t < CardTime.Iris) pen.inScene("london ")(london.draw(CardTime.Iris, amb))
    else if (t > CardTime.London && t < CardTime.Calendar)
      pen.inScene("calendar ")(calendarNow.draw(CardTime.Calendar + 0.9, amb, content))
    else if (t > CardTime.Calendar && t < CardTime.Words)
      pen.inScene("sunrise ")(sunrise.draw(CardTime.Dawn, amb, content))
    else ()

  /** Draws the picture at `t` seconds. It gives the place of the rocket while Sydney shows. */
  def draw(t: Double, amb: Double, content: CardContent, effort: Effort): Option[RocketPlace] = {
    pen.begin(amb, effort)
    val toSeoul  = seg(t, CardTime.Seoul, CardTime.Seoul + 1.4)
    val toLondon = inOut(seg(t, CardTime.Iris, CardTime.London))
    val rocket   = Option.when(toSeoul < 1.0)(pen.inScene("sydney ")(sydney.draw(t, amb)))
    if (toSeoul > 0.0 && toLondon < 1.0) pen.over(ease(toSeoul))(pen.inScene("seoul ")(seoul.draw(t, amb))) else ()
    if (t > CardTime.Seoul - 0.8 && toLondon < 1.0)
      seoul.snow(t, amb, seg(t, CardTime.Seoul - 0.8, CardTime.Seoul + 1.0))
    else ()
    if (toLondon > 0.0 && t < CardTime.Calendar + 0.3)
      pen.inScene("london ")(if (toLondon < 1.0) openLondon(t, amb, toLondon) else london.draw(t, amb))
    else ()
    if (t >= CardTime.Calendar && t < CardTime.Dawn + CardTime.RoomFade)
      pen.over(seg(t, CardTime.Calendar, CardTime.Calendar + 0.3))(
        pen.inScene("calendar ")(calendarNow.draw(t, amb, content))
      )
    else ()
    if (t >= CardTime.Dawn)
      pen.over(ease(seg(t, CardTime.Dawn, CardTime.Dawn + CardTime.RoomFade)))(
        pen.inScene("sunrise ")(sunrise.draw(t, amb, content))
      )
    else ()
    if (t >= CardTime.Dawn && t < CardTime.Sink) fallingCircle(t) else ()
    if (effort =!= Effort.Exact) pen.prepareSometimes(drawNext(t, amb, content)) else ()

    val withSun = t >= CardTime.Dawn
    pen.end(
      Finish.Paper(
        pen.D * clamp(math.min(pen.W, pen.H * 1.2) / 760.0, 0.62, 1.8),
        if (withSun) 0.13 else 0.85,
        if (withSun) LightKind.Sun else LightKind.Sparks,
      )
    )
    rocket
  }
}

object CardPainter {

  /** The painter for a canvas on the page, or the reason why the browser cannot draw the card. */
  def make(canvas: dom.HTMLCanvasElement): Either[String, CardPainter] =
    Stage.make(canvas, PaperShader.noise).map(new CardPainter(_))
}

/** The postcards on the wall of the calendar: a small picture of each place, 440 x 293, with its light. They have their own
  * stage and pen, which go away after the last one.
  */
final private[paint] class Postcards private (stage: Option[Stage]) {

  // scalafix:off DisableSyntax.var
  /** What draws the postcards, until the last one is there. */
  private var desk: Option[(Stage, Pen, Journey)] = stage.map { made =>
    val pen = new Pen(made, KoreanFlag.picture(720.0))
    pen.resize(Postcards.Width, Postcards.Height, 1.5, 1)
    (made, pen, new Journey(pen))
  }

  private var made: Vector[Canvas2d] = Vector.empty
  // scalafix:on DisableSyntax.var

  private val scenes: Vector[Journey => Unit] = Vector(
    { journey =>
      val _ = journey.sydney.draw(CardTime.Burst + 2.38, 9)
    },
    _.seoul.draw(lerp(CardTime.Push, CardTime.Close, 0.357), 9),
    _.london.draw(CardTime.HandsStart + 0.6, 9),
  )

  /** Makes the next postcard. It gives `true` when all of them are there. */
  def next(): Boolean = desk.fold(true) {
    case (stage, pen, journey) =>
      scenes.lift(made.length).foreach { scene =>
        pen.begin(9, Effort.Exact)
        scene(journey)
        pen.end(Finish.Plain)
        val picture = Canvas2d.make()
        picture.canvas.width = stage.picture.width
        picture.canvas.height = stage.picture.height
        picture.drawImage(stage.picture, 0, 0, stage.picture.width.toDouble, stage.picture.height.toDouble)
        made = made :+ picture
        if (made.length === scenes.length) {
          pen.close()
          desk = none
        } else ()
      }
      made.length === scenes.length
  }

  @scala.annotation.tailrec
  def all(): Vector[Canvas2d] = if (next()) made else all()
}

private[paint] object Postcards {

  private val Width: Double  = 440.0
  private val Height: Double = 293.0

  /** With no second stage in the browser, there are no postcards. */
  def start(): Postcards =
    new Postcards(Stage.make(Canvas2d.bare(), PaperShader.noNoise).toOption)
}
