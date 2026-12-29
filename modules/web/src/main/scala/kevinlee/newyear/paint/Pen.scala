package kevinlee.newyear.paint

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import kevinlee.newyear.card.Color.hex
import kevinlee.newyear.card.Ease.*
import kevinlee.newyear.card.Color
import kevinlee.newyear.paint.Canvas2d.*
import kevinlee.newyear.sheet.*

import scala.collection.mutable

/** How a scene maps its own units to the picture. `scale` is in pixels for a unit, `zoom` is how much closer the camera is
  * than at the start, and `cx` and `cy` are the middle of the picture in units.
  */
final private[paint] case class View(scale: Double, zoom: Double, cx: Double, cy: Double, width: Double, height: Double)

private[paint] object View {
  extension (v: View) {
    def x(u: Double): Double    = (u - v.cx) * v.scale + v.width / 2.0
    def y(u: Double): Double    = (u - v.cy) * v.scale + v.height / 2.0
    def moved(dx: Double): View = v.copy(cx = v.cx + dx)

    /** From the units of the scene to pixels, `dx` units to the right. */
    def place(dx: Double): Affine =
      Affine.moved(v.width / 2.0, v.height / 2.0).scale(v.scale, v.scale).move(dx - v.cx, -v.cy)
  }
}

/** Where the camera looks. At the start, the picture shows at least `focus` units of width and `tall` units of height, and
  * the ground is at the part `ground` of the height. `k` moves the camera from there to the point `px`, `py`, which is
  * `largest` times closer.
  */
final private[paint] case class Shot(
  focus: Double,
  tall: Double,
  ground: Double,
  k: Double,
  px: Double,
  py: Double,
  largest: Double => Double,
)

/** How a scene lays a sheet. `key` is its name in the scene. `place` goes from the units of the sheet to the pixels of the
  * page, and it can change in each frame with no new drawing. `shadow` is how high the sheet is above the sheet below it, and
  * `a` is its opacity. `area` is the part with the drawing, in the units of the sheet. With no `area`, it is the whole screen.
  */
final private[paint] case class Lay(
  key: String,
  place: Affine,
  shadow: Double,
  a: Double,
  refresh: Refresh,
  area: Option[Area],
)

private[paint] object Lay {

  /** A sheet in the pixels of the page. */
  def flat(key: String, shadow: Double, refresh: Refresh): Lay = Lay(key, Affine.Identity, shadow, 1.0, refresh, none)

  /** A sheet in the units of a view, `dx` units to the right. */
  def in(v: View, dx: Double, key: String, shadow: Double, refresh: Refresh): Lay =
    Lay(key, v.place(dx), shadow, 1.0, refresh, none)

  extension (lay: Lay) {
    def within(left: Double, top: Double, right: Double, bottom: Double): Lay =
      lay.copy(area = Area(left, top, right, bottom).some)
    def fade(a: Double): Lay                                                  = lay.copy(a = a)
    def placed(change: Affine => Affine): Lay                                 = lay.copy(place = change(lay.place))
  }
}

/** How much a [[Pen]] can draw in 1 frame. */
enum Effort derives Eq {

  /** All of it, so that a picture depends only on its moment. */
  case Exact

  /** Only the necessary sheets and some more. The others keep their picture for some frames. */
  case Smooth
}

/** Draws the sheets of paper. Every part of a scene is a sheet that throws a shadow on the sheets below it. A sheet is a
  * picture on the graphics chip. When only its place changes, the [[Stage]] moves the picture. The pen draws it again only
  * when its content changes, because a drawing takes a phone much longer than a movement.
  *
  * The sparks and the sun are light, and they are on their own picture, because the shader adds them to the paper at the end.
  * A sheet hides the light behind it.
  *
  * This is the imperative boundary of the drawing, so its state is in variables.
  */
final private[paint] class Pen(stage: Stage, flag: Canvas2d) {

  /** For the measures of texts, when no sheet is in work. */
  private val desk: Canvas2d = Canvas2d.make()

  // scalafix:off DisableSyntax.var
  /** The canvas of the sheet in work. */
  var c: Canvas2d = desk
  var W: Double   = 1.0
  var H: Double   = 1.0

  /** The pixels of the picture for each pixel of the page. */
  var D: Double     = 1.0
  var tall: Boolean = false

  private var effort: Effort = Effort.Exact

  /** How much light a sheet hides. */
  var veil: Double = 1.0

  /** The time of the small movements. */
  private var now: Double    = 0.0
  private var frame: Int     = 0
  private var scene: String  = ""
  private var page: Layer    = stage.begin()
  private var lit: Boolean   = false
  private var mute: Boolean  = false
  private var ahead: Boolean = false

  /** The glows of the sheet in work. They come after the sheet, so that they have no shadow. */
  private var glows: List[Glow]     = Nil
  private var working: Boolean      = false
  private var firstStrip: Boolean   = false
  private var waiting: List[Work]   = Nil
  private var current: Option[Work] = none

  /** Old pictures. The commands of this frame can still use them. */
  private var gone: List[Picture] = Nil

  /** The canvases for the strips, by size. */
  private var strips: Recent[(Int, Int), Canvas2d] = Recent.empty[(Int, Int), Canvas2d]
  // scalafix:on DisableSyntax.var

  private val pictures: mutable.Map[String, Picture] = mutable.Map.empty[String, Picture]
  private val lastDraw: mutable.Map[String, Int]     = mutable.Map.empty[String, Int]
  private val lastUse: mutable.Map[String, Int]      = mutable.Map.empty[String, Int]
  private val paths: mutable.Map[String, Path]       = mutable.Map.empty[String, Path]

  /** A sheet that gets a new picture, strip by strip. */
  final private class Work(
    val key: String,
    val draw: () => Unit,
    val drawn: Drawn,
    val paper: GlTexture,
    val left: Double,
    val top: Double,
    val blur: Double,
  ) {
    // scalafix:off DisableSyntax.var
    var y: Int            = 0
    var found: List[Glow] = Nil
    // scalafix:on DisableSyntax.var
  }

  def resize(width: Double, height: Double, density: Double, share: Double): Unit = {
    W = width
    H = height
    D = math.min(density, if (width * height < 720000.0) 2.0 else 1.5) * share
    tall = width < height * 0.9
    forget()
    stage.resize(math.round((W * D).toFloat), math.round((H * D).toFloat))
  }

  /** Forgets all pictures. The next frame draws them again. */
  def forget(): Unit = {
    pictures.values.foreach(stage.free)
    pictures.clear()
    lastUse.clear()
    lastDraw.clear()
    (waiting ++ current.toList).foreach(work => stage.free(unfinished(work)))
    waiting = Nil
    current = none
    strips.all.foreach(_.release())
    strips = Recent.empty[(Int, Int), Canvas2d]
  }

  /** Gives the memory of all canvases back. The pen cannot draw after this. */
  def close(): Unit = {
    forget()
    desk.release()
    flag.release()
    stage.close()
  }

  private def unfinished(work: Work): Picture =
    new Picture(work.paper, none, work.left, work.top, Nil, work.drawn)

  /** [[forget]] only the sheets with these names. */
  def forget(those: String => Boolean): Unit = {
    pictures.keys.filter(those).toList.foreach { key =>
      pictures.remove(key).foreach(stage.free)
      val _ = lastDraw.remove(key)
    }
    (waiting ++ current.toList).map(_.key).filter(those).foreach(drop)
  }

  /** Starts a frame. `amb` is the time of the small movements. */
  def begin(amb: Double, how: Effort): Unit = {
    effort = how
    now = amb
    frame = frame + 1
    page = stage.begin()
    lit = false
    veil = 1.0
  }

  /** Ends a frame and shows it. */
  def end(finish: Finish): Unit = {
    stage.show(page, lit, finish)
    gone.foreach(stage.free)
    gone = Nil
    effort match {
      case Effort.Exact => ()
      case Effort.Smooth =>
        waiting.filter(work => frame - lastUse.getOrElse(work.key, 0) > Pen.WaitFrames).foreach(work => drop(work.key))
        workOn(Pen.Budget)
    }
    lastUse.toList.foreach {
      case (key, used) =>
        if (frame - used > Pen.KeepFrames) {
          pictures.remove(key).foreach(stage.free)
          val _ = lastDraw.remove(key)
          val _ = lastUse.remove(key)
        } else ()
    }
    val (old, kept) = strips.dropOld(frame, Pen.KeepFrames)
    old.foreach(_.release())
    strips = kept
    if (frame % Pen.KeepFrames === 0) stage.clean() else ()
  }

  /** The names of the sheets in `f` belong to this scene. */
  def inScene[A](name: String)(f: => A): A = {
    val before = scene
    scene = name
    val made   = f
    scene = before
    made
  }

  /** Whether the pen draws a scene that comes soon. */
  def preparing: Boolean = ahead

  /** Draws the sheets of a scene that comes soon, a bit in each frame. Nothing of it shows. */
  def prepareSometimes(f: => Unit): Unit = if (frame % 4 === 0) prepare(f) else ()

  private def prepare(f: => Unit): Unit = {
    val (wasMute, wasVeil) = (mute, veil)
    ahead = true
    mute = true
    f
    ahead = false
    mute = wasMute
    veil = wasVeil
  }

  // --- shapes ---------------------------------------------------------------------------------------------

  def path(d: String): Path = paths.getOrElseUpdate(d, new Path(d))

  private def stops(g: Gradient, colors: Seq[Color]): Gradient = {
    colors.zipWithIndex.foreach {
      case (color, i) => g.addColorStop(i.toDouble / (colors.length - 1).toDouble, color.css)
    }
    g
  }

  /** A gradient from the top to the bottom. */
  def down(y0: Double, y1: Double, colors: Color*): Gradient = stops(c.createLinearGradient(0, y0, 0, y1), colors)

  /** A gradient from the left to the right. */
  def across(x0: Double, x1: Double, colors: Color*): Gradient = stops(c.createLinearGradient(x0, 0, x1, 0), colors)

  def ink(f: Ink): Unit = c.fillStyle = f.js

  def box(x: Double, y: Double, w: Double, h: Double, f: Ink): Unit = {
    ink(f)
    c.fillRect(x, y, w, h)
  }

  def fill(d: String, f: Ink): Unit = {
    ink(f)
    c.fill(path(d))
  }

  /** [[fill]] for a path that changes with the time. */
  def fillNow(d: String, f: Ink): Unit = {
    ink(f)
    c.fill(new Path(d))
  }

  def line(d: String, s: Ink, w: Double): Unit = {
    c.strokeStyle = s.js
    c.lineWidth = w
    c.stroke(path(d))
  }

  /** [[line]] for a path that changes with the time. */
  def lineNow(d: String, s: Ink, w: Double): Unit = {
    c.strokeStyle = s.js
    c.lineWidth = w
    c.stroke(new Path(d))
  }

  def round(x: Double, y: Double, w: Double, h: Double, r: Double, f: Ink): Unit = {
    ink(f)
    c.beginPath()
    c.roundBox(x, y, w, h, r)
    c.fill()
  }

  def disc(x: Double, y: Double, r: Double, f: Ink): Unit = {
    ink(f)
    c.beginPath()
    c.arc(x, y, math.max(0.0, r), 0, Tau)
    c.fill()
  }

  def oval(x: Double, y: Double, rx: Double, ry: Double, f: Ink, a: Double): Unit = {
    ink(f)
    c.beginPath()
    c.ellipse(x, y, rx, ry, a, 0, Tau)
    c.fill()
  }

  def oval(x: Double, y: Double, rx: Double, ry: Double, f: Ink): Unit = oval(x, y, rx, ry, f, 0.0)

  def ring(x: Double, y: Double, r: Double, s: Ink, w: Double): Unit = {
    c.strokeStyle = s.js
    c.lineWidth = w
    c.beginPath()
    c.arc(x, y, math.max(0.0, r), 0, Tau)
    c.stroke()
  }

  def text(s: String, x: Double, y: Double, size: Double, f: Ink, family: String, weight: Int): Unit = {
    c.font = s"$weight ${size}px $family"
    c.textAlign = "center"
    ink(f)
    c.fillText(s, x, y)
  }

  def text(s: String, x: Double, y: Double, size: Double, f: Ink): Unit = text(s, x, y, size, f, CardFonts.Hand, 400)

  /** Runs `f` and then takes back its changes of the canvas. */
  def saved(f: => Unit): Unit = {
    c.save()
    f
    c.restore()
  }

  /** The right and the left side of a thing. */
  def bothSides(f: Double => Unit): Unit = {
    f(-1.0)
    f(1.0)
  }

  def drawFlag(x: Double, y: Double, w: Double, h: Double, part: Double, parts: Double): Unit =
    c.drawImage(flag.canvas, part * 720.0, 0, 720.0 / parts, 480, x, y, w, h)

  // --- glows and light ------------------------------------------------------------------------------------

  /** A soft light in paper cut style: 3 discs. */
  def glow(x: Double, y: Double, r: Double, color: Color, a: Double): Unit =
    if (a <= 0.01) ()
    else if (working) {
      if (firstStrip) {
        val m = c.getTransform()
        glows = Glow(
          m.a * x + m.c * y + m.e,
          m.b * x + m.d * y + m.f,
          r * math.sqrt(math.abs(m.a * m.d - m.b * m.c)),
          color,
          a,
        ) :: glows
      } else ()
    } else shapes(halo(_, Glow(x, y, r, color, a)))

  /** A soft light in the units of `place`. */
  def glowIn(place: Affine, x: Double, y: Double, r: Double, color: Color, a: Double): Unit =
    glow(place.x(x, y), place.y(x, y), r * place.size, color, a)

  private def halo(s: Shapes, g: Glow): Unit = List(0.62, 0.4, 0.22).zipWithIndex.foreach {
    case (q, i) => s.disc(g.x, g.y, g.radius * q, g.color, math.min(0.5, g.a * (0.2 + i * 0.13)))
  }

  private def device: Affine = Affine.scaled(D, D)

  /** Draws simple shapes on the picture, in the pixels of the page. */
  def shapes(f: Shapes => Unit): Unit = if (ahead) ()
  else {
    val shapes = new Shapes(device)
    f(shapes)
    stage.shapes(page, shapes, Blend.Over, none)
  }

  /** [[shapes]] of paper. They hide the light behind them. */
  def solid(f: Shapes => Unit): Unit = if (ahead) ()
  else {
    val made = new Shapes(device)
    f(made)
    stage.shapes(page, made, Blend.Over, none)
    if (lit && !mute) stage.lamp.foreach(stage.shapes(_, made, Blend.Erase, none)) else ()
  }

  /** Runs `f`, which shows only above the line `y`. */
  def above(y: Double)(f: => Unit): Unit = {
    val both = page :: stage.lamp.filterNot(_ => mute).toList
    both.foreach(stage.keepAbove(_, (y * D).some))
    f
    both.foreach(stage.keepAbove(_, none))
  }

  /** Adds light, in the units of `place`. */
  def light(place: Affine)(f: Shapes => Unit): Unit = lightBelow(place, none)(f)

  /** Adds light in the pixels of the page. */
  def light(f: Shapes => Unit): Unit = light(Affine.Identity)(f)

  /** [[light]] only below a wave. */
  def lightBelow(wave: Wave)(f: Shapes => Unit): Unit = lightBelow(Affine.Identity, wave.larger(D).some)(f)

  private def lightBelow(place: Affine, wave: Option[Wave])(f: Shapes => Unit): Unit = if (mute || ahead) ()
  else {
    val made = new Shapes(device.andThen(place))
    f(made)
    if (made.isEmpty) ()
    else {
      lit = true
      stage.lamp.foreach(stage.shapes(_, made, Blend.Lighter, wave))
    }
  }

  /** A light that covers the light behind it, and that needs a canvas. */
  def lightSheet(lay: Lay)(f: => Unit): Unit = if (mute || ahead) ()
  else
    pictureOf(lay)(f).foreach {
      case (picture, moved) =>
        lit = true
        stage.addLight(picture, moved)
    }

  /** Colors from the top of the page to the line `bottom`. */
  def sky(bottom: Double, colors: Color*): Unit = if (ahead) () else stage.sky(page, bottom * D, colors)

  /** A sheet of water from the wave down to the bottom of the page. */
  def water(wave: Wave, shadow: Double, color: Color, foam: Option[Foam]): Unit = if (ahead) ()
  else {
    val large = wave.larger(D)
    val line  = foam.map(q => q.copy(below = q.below * D, width = q.width * D))
    stage.water(page, large, color, line, shadowOf(shadow), Blend.Over)
    if (lit && !mute) stage.lamp.foreach(stage.water(_, large, color, none, Shadow(0, 0, 0), Blend.Erase)) else ()
  }

  // --- sheets --------------------------------------------------------------------------------------------

  private def shadowOf(height: Double): Shadow = {
    val q = height * math.min(W, H * 1.4) / 900.0 * D
    Shadow(11.0 * q, 3.2 * q, 5.5 * q)
  }

  private def screen: Area = Area(0, 0, math.round((W * D).toFloat).toDouble, math.round((H * D).toFloat).toDouble)

  /** One sheet of paper. */
  def sheet(lay: Lay)(f: => Unit): Unit = if (working) saved(f)
  else
    pictureOf(lay)(f).foreach {
      case (picture, moved) =>
        stage.sheet(page, picture, moved, shadowOf(lay.shadow), lay.a)
        if (lit && !mute) stage.erase(picture, moved, lay.a * veil) else ()
        if (picture.glows.isEmpty) ()
        else {
          val shapes = new Shapes(moved)
          picture.glows.reverse.foreach(halo(shapes, _))
          stage.shapes(page, shapes, Blend.Over, none)
        }
    }

  /** The picture of a sheet and its movement since somebody drew it, or nothing when it is outside of the screen. */
  private def pictureOf(lay: Lay)(f: => Unit): Option[(Picture, Affine)] = {
    val key    = scene + lay.key
    val place  = device.andThen(lay.place)
    val shadow = shadowOf(lay.shadow)
    val edge   = shadow.blur * 1.5 + shadow.dy + 2.0
    val whole  = lay.area.fold(screen)(_.after(place).grown(edge))
    val wanted = whole.common(screen)
    if (wanted.isEmpty || place.inverse.isEmpty) none
    else {
      lastUse.update(key, frame)
      val need = effort match {
        // The same sheet can be in a frame at some places, such as a letter.
        case Effort.Exact => if (lastDraw.get(key).contains_(frame)) Need.Fine else Need.Now
        case Effort.Smooth =>
          pictures
            .get(key)
            .fold(Need.Now)(old => if (ahead) Need.Fine else Refresh.need(old.drawn, lay.refresh, now, place, wanted))
      }

      // A bit more than the screen, so that a small movement needs no new picture.
      def work: Work = {
        val margin = effort match {
          case Effort.Exact => 0.0
          case Effort.Smooth => Pen.Margin
        }
        // A small sheet is drawn as a whole, so it can go anywhere with no new picture.
        val small  = effort =!= Effort.Exact && whole.width * whole.height < Pen.Small
        val area   = if (small) whole else whole.common(lay.area.fold(screen)(_ => screen.grown(margin)))
        val all    = area === whole
        val left   = math.floor(area.left)
        val top    = math.floor(area.top)
        val w      = Pen.upTo(area.right - left, 32)
        val h      = Pen.upTo(area.bottom - top, 32)
        new Work(key, () => f, Drawn(lay.refresh, now, place, area, all), stage.blank(w, h), left, top, shadow.blur)
      }
      need match {
        case Need.Fine => ()
        case Need.Soon => if (known(key)) () else waiting = waiting :+ work
        case Need.Now =>
          if (ahead) {
            if (known(key)) () else waiting = waiting :+ work
          } else {
            drop(key)
            val all = work
            while_(!step(all))
          }
      }
      pictures.get(key).filterNot(_ => ahead).flatMap { picture =>
        picture.drawn.place.inverse.map(back => (picture, place.andThen(back)))
      }
    }
  }

  @scala.annotation.tailrec
  private def while_(again: => Boolean): Unit = if (again) while_(again) else ()

  private def known(key: String): Boolean = current.exists(_.key === key) || waiting.exists(_.key === key)

  private def drop(key: String): Unit = {
    (waiting ++ current.toList).filter(_.key === key).foreach(work => stage.free(unfinished(work)))
    waiting = waiting.filterNot(_.key === key)
    current = current.filterNot(_.key === key)
  }

  private def strip(w: Int, h: Int): Canvas2d = {
    val canvas = strips.find((w, h)).getOrElse {
      val made = Canvas2d.make()
      made.canvas.width = w
      made.canvas.height = h
      made
    }
    strips = strips.use((w, h), canvas, frame)
    canvas
  }

  /** Draws 1 strip of a sheet. It gives `true` when the picture is ready. */
  private def step(work: Work): Boolean = {
    val h      = math.min(Pen.Strip, work.paper.height - work.y)
    val target = strip(work.paper.width, h)
    val before = c
    c = target
    glows = Nil
    working = true
    firstStrip = work.y === 0
    c.setTransform(1, 0, 0, 1, 0, 0)
    c.globalAlpha = 1.0
    c.clearRect(0, 0, work.paper.width, h)
    val m      = work.drawn.place
    c.setTransform(m.a, m.b, m.c, m.d, m.e - work.left, m.f - work.top - work.y)
    saved(work.draw())
    working = false
    c = before
    if (work.y === 0) work.found = glows.map(g => g.copy(x = g.x + work.left, y = g.y + work.top)) else ()
    stage.upload(work.paper, work.y, target.canvas)
    work.y = work.y + h
    if (work.y < work.paper.height) false
    else {
      val shade = Option.when(work.blur > 0.0)(stage.shadeOf(work.paper, work.blur))
      pictures
        .put(work.key, new Picture(work.paper, shade, work.left, work.top, work.found, work.drawn))
        .foreach(old => gone = old :: gone)
      lastDraw.update(work.key, frame)
      true
    }
  }

  /** Works on the waiting sheets until it drew `pixels`. */
  @scala.annotation.tailrec
  private def workOn(pixels: Double): Unit = if (pixels <= 0.0) ()
  else
    current match {
      case Some(work) =>
        val size = work.paper.width.toDouble * math.min(Pen.Strip, work.paper.height - work.y)
        if (step(work)) current = none else ()
        workOn(pixels - size - Pen.StepCost)
      case None =>
        waiting match {
          case first :: rest =>
            waiting = rest
            current = first.some
            workOn(pixels)
          case Nil => ()
        }
    }

  def view(shot: Shot): View = {
    val s0 = math.min(H / shot.tall, W / shot.focus)
    val z  = math.max(1.0, shot.largest(s0))
    val k  = math.pow(z, shot.k)
    val w  = if (z > 1.0) (1.0 - 1.0 / k) / (1.0 - 1.0 / z) else 0.0
    View(s0 * k, k, lerp(0.0, shot.px, w), lerp((0.5 - shot.ground) * H / s0, shot.py, w), W, H)
  }

  // --- the frame -----------------------------------------------------------------------------------------

  /** Draws `f` over the picture with the opacity `a`. */
  def over(a: Double)(f: => Unit): Unit =
    if (a >= 1.0 || ahead) f
    else {
      val layer = onLayer(f)
      stage.copy(page, layer, a, none)
      if (lit) stage.eraseAll(layer, a) else ()
    }

  /** Draws `f` over the picture with the opacity `a`, and all of it outside of a circle. */
  def around(x: Double, y: Double, radius: Double, a: Double)(f: => Unit): Unit = if (ahead) f
  else {
    val layer = onLayer(f)
    stage.copy(page, layer, 1.0, (x * D, y * D, radius * D).some)
    stage.copy(page, layer, a, none)
  }

  private def onLayer(f: => Unit): Layer = {
    val (before, wasMute) = (page, mute)
    val layer             = stage.next()
    page = layer
    mute = true
    f
    mute = wasMute
    page = before
    stage.finish(layer)
    layer
  }

  // --- things that more than 1 scene has -------------------------------------------------------------------

  def stars(count: Int, seed: Int, amb: Double, h: Double, a: Double): Unit =
    if (a <= 0.0) ()
    else
      shapes { shapes =>
        val r     = Dice(seed)
        val k     = math.max(0.8, math.min(W, H) / 620.0)
        val color = hex("#fff3d6")
        (0 until count).foreach { i =>
          val x    = r.roll() * W
          val y    = r.roll() * h
          val q    = r.roll()
          val show = a * (0.35 + 0.6 * q) * (0.72 + 0.28 * math.sin(amb * (1.0 + q * 2.0) + i))
          if (i % 4 === 0) shapes.star(x, y, (2.2 + q * 3.4) * k, color, show)
          else shapes.disc(x, y, (0.5 + q * 0.9) * k, color, show)
        }
      }

  /** The houses of a city from `x0` to `x1`, with a part `share` of the windows lit. */
  def city(
    x0: Double,
    x1: Double,
    h0: Double,
    h1: Double,
    color: Color,
    window: Color,
    seed: Int,
    share: Double
  ): Unit = {
    val r = Dice(seed)

    def windows(x: Double, w: Double, h: Double): Unit =
      steps(0.8, w - 0.8, 1.3) { i =>
        steps(1.4, h - 0.6, 1.8) { y =>
          if (r.roll() < share) {
            c.globalAlpha = 0.45 + 0.5 * r.roll()
            box(x + i, -h + y, 0.66, 0.86, window)
          } else ()
        }
      }

    @scala.annotation.tailrec
    def house(x: Double): Unit =
      if (x >= x1) ()
      else {
        val w   = 4.0 + r.roll() * 6.0
        val h   = lerp(h0, h1, r.roll() * r.roll())
        val top = r.roll()
        box(x, -h, w + 0.15, h + 1.0, color)
        if (top < 0.3) box(x + w * 0.25, -h - 1.6, w * 0.5, 2, color)
        else if (top < 0.45) box(x + w * 0.5, -h - 4.5, 0.35, 5, color)
        else if (top < 0.6) fill(s"M$x ${-h + 0.1}L${x + w} ${-h + 0.1}V${-h - 2.4}Z", color)
        else ()
        windows(x, w, h)
        c.globalAlpha = 1.0
        house(x + w + r.roll() * 0.5)
      }
    house(x0)
  }

  /** Runs `f` for `from`, `from + step` and so on, below `to`. It adds the step each time, as the loops of the mock-up do. */
  def steps(from: Double, to: Double, step: Double)(f: Double => Unit): Unit = {
    @scala.annotation.tailrec
    def loop(x: Double): Unit =
      if (x >= to) ()
      else {
        f(x)
        loop(x + step)
      }
    loop(from)
  }

  /** The path of a round heap, for a cloud or for snow. */
  def bump(x: Double, y: Double, w: Double, h: Double, seed: Int): Unit = {
    val r = Dice(seed)
    val n = math.max(4, (w / h * 1.1 + 0.5).toInt)
    c.beginPath()
    (0 until n).foreach { i =>
      val u = (i + 0.5) / n
      val q = h * (0.34 + 0.66 * math.sin(u * math.Pi)) * (0.78 + r.roll() * 0.4)
      c.moveTo(x - w / 2.0 + w * u + w / n, y - q * 0.4)
      c.ellipse(x - w / 2.0 + w * u, y - q * 0.4, w / n * 0.95, q * 0.72, 0, 0, Tau)
    }
    c.roundBox(x - w / 2.0, y - h * 0.34, w, h * 0.44, h * 0.2)
  }

  def cloud(x: Double, y: Double, w: Double, h: Double, color: Color, edge: Color, seed: Int): Unit = saved {
    ink(edge)
    bump(x, y, w, h, seed)
    c.fill()
    c.clip()
    ink(color)
    bump(x + w * 0.025, y + h * 0.2, w, h, seed)
    c.fill()
  }

  /** The water below `yw`: 6 bands with bars of light. */
  def bands(yw: Double, amb: Double, colors: IndexedSeq[Color], bars: List[WaterLight]): Unit =
    (0 until 6).foreach { i =>
      def edge(k: Int): Double = yw + math.pow(k / 6.0, 1.25) * (H - yw)
      val y0                   = edge(i)
      val y1                   = edge(i + 1)
      val height               = if (i === 0) 0.0 else (1.2 + i * 1.1) * H / 760.0
      val length               = (46.0 + i * 26.0) * H / 760.0
      val turn                 = if (i % 2 === 0) -1.0 else 1.0
      val wave                 = Wave(y0, height, length, amb * (0.6 + i * 0.1) * turn + i * 2.0, 0, 1, 0)
      water(wave, 0.6, Color.ramp(colors, i / 5.0), none)
      shapes { shapes =>
        val r = Dice(i * 7 + 3)
        bars.filter(_.strength > 0.02).foreach { bar =>
          (0 until 3).foreach { j =>
            val q = bar.width * (0.4 + r.roll() * 0.6) *
              (0.75 + 0.25 * math.sin(amb * 1.6 + i * 2.0 + j + bar.phase))
            val h = clamp((y1 - y0) * 0.13, 1.4, 5.0)
            shapes.bar(
              bar.x - q / 2.0 + (r.roll() - 0.5) * bar.width * 0.5 + math.sin(amb + i + j) * bar.width * 0.05,
              y0 + (y1 - y0) * (0.28 + j * 0.24),
              q,
              h,
              h / 2.0,
              bar.color,
              bar.strength * (1.0 - i * 0.09),
            )
          }
        }
      }
    }

  /** The rings of a sound, as dashed lines. `age` is in seconds after the ring of the bell. */
  def soundRings(x: Double, y: Double, count: Int, age: Double, gap: Double, life: Double, color: Color)(
    radius: Double => Double
  )(style: Double => (Double, Double)): Unit = shapes { shapes =>
    (0 until count).foreach { i =>
      val q = (age - i * gap) / life
      if (q > 0.0 && q < 1.0) {
        val (a, width) = style(q)
        shapes.ring(x, y, radius(out(q)), width * math.max(1.0, H / 720.0), H * 0.03, H * 0.016, color, a)
      } else ()
    }
  }
}

private[paint] object Pen {

  /** The height of the strips of a new picture, in pixels. A large picture takes some frames. */
  private val Strip: Int = 256

  /** How many pixels a frame can draw for the sheets that can wait. */
  private val Budget: Double = 130000.0

  /** The time that each strip needs also when it is small, in pixels. */
  private val StepCost: Double = 40000.0

  /** How much more than the screen a picture has at each side, in pixels. */
  private val Margin: Double = 40.0

  /** A sheet with fewer pixels is always drawn as a whole. */
  private val Small: Double = 400000.0

  /** After this many frames, a picture or a strip that nobody used goes away. */
  private val KeepFrames: Int = 240

  /** After this many frames, nobody waits any more for a new picture of a sheet. */
  private val WaitFrames: Int = 8

  /** `x`, up to the next multiple of `step`. Pictures of the same size can use the same memory. */
  private def upTo(x: Double, step: Int): Int = math.max(1, math.ceil(x / step).toInt) * step
}

/** A light above the water, with its bars on the water. */
final private[paint] case class WaterLight(x: Double, width: Double, color: Color, strength: Double, phase: Double)

private[paint] object WaterLight {
  def apply(x: Double, width: Double, color: Color, strength: Double): WaterLight =
    WaterLight(x, width, color, strength, x)
}

/** The fonts of the drawing. */
private[paint] object CardFonts {
  val Hand: String = "'Gochi Hand','Gaegu',cursive"

  /** The signs in Seoul. `font-signs.css` has only their characters, see `tools/fonts/signs.py`. */
  val Sign: String = "'Gochi Hand','Sign Hand',cursive"

  val Number: String = "'Sign Number',Georgia,serif"

  /** The Chinese characters of the sign in Seoul, and the numerals of Big Ben. */
  val Serif: String = "'Sign Serif',Georgia,serif"
}
