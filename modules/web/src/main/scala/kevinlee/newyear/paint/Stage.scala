package kevinlee.newyear.paint

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import kevinlee.newyear.card.Color
import kevinlee.newyear.sheet.{Affine, Drawn}
import org.scalajs.dom
import org.scalajs.dom.WebGLRenderingContext.*

import scala.collection.mutable
import scala.scalajs.js

/** A soft light of a sheet, 3 discs, in the pixels of the picture of the sheet. */
final private[paint] case class Glow(x: Double, y: Double, radius: Double, color: Color, a: Double)

/** The picture of a sheet on the graphics chip, with the soft shadow of the sheet. `drawn` tells how the sheet was then. */
final private[paint] class Picture(
  val paper: GlTexture,
  val shade: Option[GlTexture],
  val left: Double,
  val top: Double,
  val glows: List[Glow],
  val drawn: Drawn,
)

/** The shadow of a sheet in pixels. */
final private[paint] case class Shadow(blur: Double, dx: Double, dy: Double)

/** The edge of a sheet of water: `y + a * sin(x / length + phase)`, with a second wave on it. In pixels. */
final private[paint] case class Wave(
  y: Double,
  a: Double,
  length: Double,
  phase: Double,
  secondA: Double,
  secondLength: Double,
  secondPhase: Double,
) {
  def at(x: Double): Double =
    y + a * math.sin(x / length + phase) + secondA * math.sin(x / secondLength + secondPhase)

  def lower(by: Double): Wave = copy(y = y + by)

  def larger(k: Double): Wave =
    Wave(y * k, a * k, length * k, phase, secondA * k, secondLength * k, secondPhase)
}

/** A line of foam on the water. */
final private[paint] case class Foam(color: Color, below: Double, width: Double)

/** What shapes and sheets do with the picture below them. */
private[paint] enum Blend derives Eq {
  case Over
  case Lighter
  case Erase
}

/** How the light goes on the paper. */
private[paint] enum LightKind {

  /** Sparks add light to the paper. */
  case Sparks

  /** The sun covers the sky behind it, so its own color stays. */
  case Sun
}

/** What the last step does with the picture. */
private[paint] enum Finish {

  /** The grain of the paper with the size `scale`, and a glow around the light with the strength `bloom`. */
  case Paper(scale: Double, bloom: Double, kind: LightKind)

  /** Only the picture and its light, for a postcard. */
  case Plain
}

/** A picture in the making. It keeps its commands until the end of the frame, because a graphics chip of a phone is slow when
  * it goes from one picture to another and back.
  */
final private[paint] class Layer(val target: GlTexture, val buffer: dom.WebGLFramebuffer) {
  val commands: mutable.ArrayBuffer[() => Unit] = mutable.ArrayBuffer.empty[() => Unit]
}

/** Puts the sheets together on the graphics chip. `Pen` draws the sheets, and this class moves them, gives them their
  * shadows, and adds the light and the grain of the paper.
  */
final private[paint] class Stage(gl: Gl, canvas: dom.HTMLCanvasElement, programs: StagePrograms, noise: GlTexture) {

  // scalafix:off DisableSyntax.var
  private var width: Int               = 1
  private var height: Int              = 1
  private var layers: Vector[Layer]    = Vector.empty
  private var usedLayers: Int          = 0
  private var finished: Vector[Layer]  = Vector.empty
  private var lampLayer: Option[Layer] = none
  // scalafix:on DisableSyntax.var

  /** Pictures that nobody uses now, by size, for the next picture of this size. */
  private val spare: mutable.Map[(Int, Int), List[GlTexture]] = mutable.Map.empty

  private val workshop: dom.WebGLFramebuffer = gl.createFramebuffer()
  private val shapeArray: js.Object          = gl.createVertexArray()
  private val plainArray: js.Object          = gl.createVertexArray()
  private val shapeBuffer: dom.WebGLBuffer   = gl.createBuffer()

  locally {
    val corners = gl.createBuffer()
    gl.bindBuffer(ARRAY_BUFFER, corners)
    gl.bufferData(ARRAY_BUFFER, Gl.Corners, STATIC_DRAW)
    List(plainArray, shapeArray).foreach { array =>
      gl.bindVertexArray(array)
      gl.bindBuffer(ARRAY_BUFFER, corners)
      gl.enableVertexAttribArray(0)
      gl.vertexAttribPointer(0, 2, FLOAT, normalized = false, 0, 0)
    }
    gl.bindBuffer(ARRAY_BUFFER, shapeBuffer)
    List((4, 0), (2, 4), (3, 6), (4, 9)).zipWithIndex.foreach {
      case ((size, from), i) =>
        gl.enableVertexAttribArray(i + 1)
        gl.vertexAttribPointer(i + 1, size, FLOAT, normalized = false, Shapes.Numbers * 4, from * 4)
        gl.vertexAttribDivisor(i + 1, 1)
    }
    gl.bindVertexArray(plainArray)
    gl.pixelStorei(UNPACK_PREMULTIPLY_ALPHA_WEBGL, 1)
    gl.disable(DEPTH_TEST)
  }

  // --- textures --------------------------------------------------------------------------------------------

  private def take(w: Int, h: Int): GlTexture = spare.get((w, h)) match {
    case Some(first :: rest) =>
      spare.update((w, h), rest)
      first
    case Some(Nil) | None => Gl.texture(gl, w, h, CLAMP_TO_EDGE, LINEAR)
  }

  private def giveBack(texture: GlTexture): Unit = {
    val key = (texture.width, texture.height)
    spare.update(key, texture :: spare.getOrElse(key, Nil))
  }

  def free(picture: Picture): Unit = {
    giveBack(picture.paper)
    picture.shade.foreach(giveBack)
  }

  /** Whether the browser took the context away. The browser tells the page about it a bit later. */
  def isLost: Boolean = gl.isContextLost()

  /** The canvas with the last picture. */
  def picture: dom.HTMLCanvasElement = canvas

  /** Ends the work on the graphics chip and gives all of its memory back, also the memory of the canvas. */
  def close(): Unit = {
    Option(gl.getExtension("WEBGL_lose_context")).foreach(
      _.asInstanceOf[js.Dynamic].loseContext() // scalafix:ok DisableSyntax.asInstanceOf
    )
    canvas.width = 0
    canvas.height = 0
  }

  /** Gives the memory of the unused pictures back. */
  def clean(): Unit = {
    spare.values.flatten.foreach(texture => gl.deleteTexture(texture.texture))
    spare.clear()
  }

  private def into(texture: GlTexture, buffer: dom.WebGLFramebuffer): Unit = {
    gl.bindFramebuffer(FRAMEBUFFER, buffer)
    gl.framebufferTexture2D(FRAMEBUFFER, COLOR_ATTACHMENT0, TEXTURE_2D, texture.texture, 0)
    gl.viewport(0, 0, texture.width, texture.height)
  }

  private def square(): Unit = gl.drawArrays(TRIANGLE_STRIP, 0, 4)

  private def layer(filter: Int): Layer = {
    val target = Gl.texture(gl, width, height, CLAMP_TO_EDGE, filter)
    val made   = new Layer(target, gl.createFramebuffer())
    into(target, made.buffer)
    made
  }

  def resize(w: Int, h: Int): Unit = if (w === width && h === height && layers.nonEmpty) ()
  else {
    (layers ++ lampLayer.toList).foreach { old =>
      gl.deleteTexture(old.target.texture)
      gl.deleteFramebuffer(old.buffer)
    }
    clean()
    width = w
    height = h
    canvas.width = w
    canvas.height = h
    layers = Vector(layer(LINEAR), layer(LINEAR))
    lampLayer = layer(LINEAR_MIPMAP_LINEAR).some
  }

  // --- the pictures of the sheets ----------------------------------------------------------------------------

  /** A picture without its shadow, for the strips. */
  def blank(w: Int, h: Int): GlTexture = take(w, h)

  /** Copies a part of a sheet. `y` is its top in the picture. */
  def upload(paper: GlTexture, y: Int, source: dom.HTMLCanvasElement): Unit = {
    Gl.bind(gl, 0, paper)
    gl.texSubImage2D(TEXTURE_2D, 0, 0, y, RGBA, UNSIGNED_BYTE, source)
  }

  /** The soft shadow of a sheet, in half of the size. */
  def shadeOf(paper: GlTexture, blur: Double): GlTexture = {
    val w     = math.max(1, paper.width / 2)
    val h     = math.max(1, paper.height / 2)
    val half  = take(w, h)
    val shade = take(w, h)
    gl.bindVertexArray(plainArray)
    gl.disable(BLEND)
    programs.blur.use()
    programs.blur.texture("T", 0)
    // A blur of a canvas is 2 times the sigma of the curve.
    programs.blur.set("sigma", math.max(0.25, blur / 2.0 / 2.0))
    Gl.bind(gl, 0, paper)
    into(half, workshop)
    programs.blur.set("way", 1.0 / w, 0.0)
    square()
    Gl.bind(gl, 0, half)
    into(shade, workshop)
    programs.blur.set("way", 0.0, 1.0 / h)
    square()
    giveBack(half)
    shade
  }

  // --- a frame -----------------------------------------------------------------------------------------------

  def begin(): Layer = {
    usedLayers = 0
    finished = Vector.empty
    lampLayer.foreach(_.commands.clear())
    next()
  }

  /** An empty picture. */
  def next(): Layer = {
    if (usedLayers >= layers.length) layers = layers :+ layer(LINEAR) else ()
    val made = layers(usedLayers)
    usedLayers = usedLayers + 1
    made.commands.clear()
    made
  }

  /** Nobody adds to this picture any more. The pictures are made in the order in which they finish. */
  def finish(made: Layer): Unit = finished = finished :+ made

  def lamp: Option[Layer] = lampLayer

  /** Puts a sheet on the picture. `moved` goes from the pixels of the time when it was drawn to the pixels of now. */
  def sheet(on: Layer, picture: Picture, moved: Affine, shadow: Shadow, a: Double): Unit = {
    val _ = on.commands.append { () =>
      gl.blendFunc(ONE, ONE_MINUS_SRC_ALPHA)
      place(picture, moved, shadow, a)
    }
  }

  /** Takes the light behind a sheet away. */
  def erase(picture: Picture, moved: Affine, a: Double): Unit = lampLayer.foreach { on =>
    on.commands.append { () =>
      gl.blendFunc(ZERO, ONE_MINUS_SRC_ALPHA)
      place(picture, moved, Shadow(0, 0, 0), a)
    }
  }

  /** A sheet with a light that covers the light behind it, such as the sun. */
  def addLight(picture: Picture, moved: Affine): Unit = lampLayer.foreach { on =>
    on.commands.append { () =>
      gl.blendFunc(ONE, ONE_MINUS_SRC_ALPHA)
      place(picture, moved, Shadow(0, 0, 0), 1.0)
    }
  }

  private def place(picture: Picture, moved: Affine, shadow: Shadow, a: Double): Unit = {
    val p        = programs.sheet
    val shade    = if (shadow.blur > 0.0) picture.shade else none
    p.use()
    gl.bindVertexArray(plainArray)
    Gl.bind(gl, 0, picture.paper)
    p.texture("T", 0)
    Gl.bind(gl, 1, shade.getOrElse(picture.paper))
    p.texture("S", 1)
    p.set("R", width.toDouble, height.toDouble)
    p.set("mx", moved.a, moved.c, moved.e)
    p.set("my", moved.b, moved.d, moved.f)
    p.set("box", picture.left, picture.top, picture.paper.width.toDouble, picture.paper.height.toDouble)
    // The shadow falls to the right and down on the screen, also when the sheet is turned.
    val (sx, sy) = moved.inverse.fold((0.0, 0.0)) { i =>
      (i.a * shadow.dx + i.c * shadow.dy, i.b * shadow.dx + i.d * shadow.dy)
    }
    p.set("shift", sx, sy)
    p.set("alpha", a)
    p.set("dark", if (shade.isDefined) 0.5 else 0.0)
    square()
  }

  /** From now on, the picture changes only above the line `y`, or everywhere. */
  def keepAbove(on: Layer, y: Option[Double]): Unit = {
    val _ = on.commands.append { () =>
      y.fold(gl.disable(SCISSOR_TEST)) { line =>
        val bottom = height - math.round(line.toFloat)
        gl.enable(SCISSOR_TEST)
        gl.scissor(0, bottom, width, height - bottom)
      }
    }
  }

  private def blend(kind: Blend): Unit = kind match {
    case Blend.Over => gl.blendFunc(ONE, ONE_MINUS_SRC_ALPHA)
    case Blend.Lighter => gl.blendFunc(ONE, ONE)
    case Blend.Erase => gl.blendFunc(ZERO, ONE_MINUS_SRC_ALPHA)
  }

  private def setWave(p: GlProgram, wave: Wave): Unit = {
    p.set("first", wave.y, wave.a, wave.length, wave.phase)
    p.set("second", wave.secondA, wave.secondLength, wave.secondPhase)
  }

  /** With `below`, the shapes show only below this wave. */
  def shapes(on: Layer, shapes: Shapes, kind: Blend, below: Option[Wave]): Unit = if (shapes.isEmpty) ()
  else {
    val _ = on.commands.append { () =>
      blend(kind)
      programs.shapes.use()
      programs.shapes.set("R", width.toDouble, height.toDouble)
      setWave(programs.shapes, below.getOrElse(Stage.NoWave))
      gl.bindVertexArray(shapeArray)
      gl.bindBuffer(ARRAY_BUFFER, shapeBuffer)
      gl.bufferData(ARRAY_BUFFER, shapes.values, STREAM_DRAW)
      gl.drawArraysInstanced(TRIANGLE_STRIP, 0, 4, shapes.count)
    }
  }

  private def setColor(p: GlProgram, name: String, color: Color): Unit = {
    val (r, g, b) = color.channels
    p.set(name, r / 255.0, g / 255.0, b / 255.0)
  }

  /** A sheet of water from the wave down to the bottom. */
  def water(on: Layer, wave: Wave, color: Color, foam: Option[Foam], shadow: Shadow, kind: Blend): Unit = {
    val _ = on.commands.append { () =>
      val p = programs.water
      blend(kind)
      p.use()
      gl.bindVertexArray(plainArray)
      p.set("R", width.toDouble, height.toDouble)
      p.set("top", wave.y - wave.a.abs - wave.secondA.abs - shadow.blur * 1.5 - 2.0)
      setWave(p, wave)
      setColor(p, "ink", color)
      p.set("shadow", math.max(0.01, shadow.blur / 2.0), shadow.dx, shadow.dy)
      p.set("dark", if (shadow.blur > 0.0) 0.5 else 0.0)
      setColor(p, "foam", foam.fold(color)(_.color))
      p.set("line", foam.fold(0.0)(_.below), foam.fold(0.0)(_.width))
      square()
    }
  }

  /** Colors from the top to the line `bottom`. */
  def sky(on: Layer, bottom: Double, colors: Seq[Color]): Unit = {
    val _ = on.commands.append { () =>
      val p     = programs.sky
      val steps = math.max(1, colors.length - 1)
      gl.blendFunc(ONE, ZERO)
      p.use()
      gl.bindVertexArray(plainArray)
      p.set("R", width.toDouble, height.toDouble)
      p.set("bottom", bottom)
      p.set("steps", steps.toDouble)
      colors.zipWithIndex.foreach { case (color, i) => setColor(p, s"c$i", color) }
      square()
    }
  }

  /** Puts a whole picture on another one. With `hole`, only the part outside of the circle `x`, `y`, `radius`, or inside of
    * it.
    */
  def copy(on: Layer, from: Layer, a: Double, circle: Option[(Double, Double, Double)]): Unit = {
    val _ = on.commands.append { () =>
      gl.blendFunc(ONE, ONE_MINUS_SRC_ALPHA)
      whole(from, a, circle)
    }
  }

  def eraseAll(from: Layer, a: Double): Unit = lampLayer.foreach { on =>
    on.commands.append { () =>
      gl.blendFunc(ZERO, ONE_MINUS_SRC_ALPHA)
      whole(from, a, none)
    }
  }

  private def whole(from: Layer, a: Double, circle: Option[(Double, Double, Double)]): Unit = {
    val p         = programs.copy
    val (x, y, r) = circle.getOrElse((0.0, 0.0, -1.0))
    p.use()
    gl.bindVertexArray(plainArray)
    Gl.bind(gl, 0, from.target)
    p.texture("T", 0)
    p.set("alpha", a)
    p.set("hole", x, height - y, r)
    square()
  }

  private def play(layer: Layer): Unit = {
    gl.bindFramebuffer(FRAMEBUFFER, layer.buffer)
    gl.viewport(0, 0, width, height)
    gl.clearColor(0, 0, 0, 0)
    gl.clear(COLOR_BUFFER_BIT)
    gl.enable(BLEND)
    layer.commands.foreach(_())
    layer.commands.clear()
  }

  /** Makes all the pictures of the frame and shows the last one. */
  def show(page: Layer, lit: Boolean, finish: Finish): Unit = {
    finished.foreach(play)
    play(page)
    val light = if (lit) lampLayer else none
    light.foreach { lamp =>
      play(lamp)
      Gl.bind(gl, 2, lamp.target)
      gl.generateMipmap(TEXTURE_2D)
    }
    gl.disable(BLEND)
    gl.bindFramebuffer(FRAMEBUFFER, null) // scalafix:ok DisableSyntax.null
    gl.viewport(0, 0, width, height)
    gl.bindVertexArray(plainArray)
    val p     = finish match {
      case Finish.Paper(_, _, _) => programs.paper
      case Finish.Plain => programs.plain
    }
    p.use()
    Gl.bind(gl, 0, page.target)
    Gl.bind(gl, 1, noise)
    p.texture("T", 0)
    p.texture("N", 1)
    p.texture("G", 2)
    p.set("R", width.toDouble, height.toDouble)
    finish match {
      case Finish.Paper(scale, bloom, kind) =>
        p.set("lit", if (light.isDefined) bloom else 0.0)
        p.set("px", scale)
        p.set(
          "sun",
          kind match {
            case LightKind.Sun => 1.0
            case LightKind.Sparks => 0.0
          },
        )
      case Finish.Plain => p.set("lit", if (light.isDefined) 1.0 else 0.0)
    }
    square()
  }
}

/** The programs of the graphics chip that [[Stage]] uses. */
final private[paint] case class StagePrograms(
  sheet: GlProgram,
  blur: GlProgram,
  copy: GlProgram,
  shapes: GlProgram,
  water: GlProgram,
  sky: GlProgram,
  paper: GlProgram,
  plain: GlProgram,
)

private[paint] object Stage {

  private val Whole: String =
    """in vec2 a;
      |out vec2 v;
      |void main() { v = a; gl_Position = vec4(a * 2. - 1., 0., 1.); }""".stripMargin

  /** The first line of the picture of a sheet is its top. */
  private val SheetVertex: String =
    """in vec2 a;
      |uniform vec3 mx, my;
      |uniform vec4 box;
      |uniform vec2 R, shift;
      |out vec2 v, s;
      |void main() {
      |  v = a; s = a - shift / box.zw;
      |  vec3 p = vec3(box.xy + a * box.zw, 1.);
      |  vec2 at = vec2(dot(mx, p), dot(my, p)) / R;
      |  gl_Position = vec4(at.x * 2. - 1., 1. - at.y * 2., 0., 1.);
      |}""".stripMargin

  private val SheetFragment: String =
    """in vec2 v, s;
      |out vec4 o;
      |uniform sampler2D T, S;
      |uniform float alpha, dark;
      |void main() {
      |  vec4 c = texture(T, v);
      |  float d = dark > 0. ? texture(S, s).a * dark : 0.;
      |  vec4 under = vec4(vec3(6., 6., 30.) / 255. * d, d) * alpha;
      |  c *= alpha;
      |  o = c + under * (1. - c.a);
      |}""".stripMargin

  private val BlurFragment: String =
    """in vec2 v;
      |out vec4 o;
      |uniform sampler2D T;
      |uniform vec2 way;
      |uniform float sigma;
      |void main() {
      |  float sum = 1., a = texture(T, v).a;
      |  int n = int(ceil(sigma * 3.));
      |  for (int i = 1; i <= n; i++) {
      |    float x = float(i), w = exp(-x * x / (2. * sigma * sigma));
      |    a += w * (texture(T, v + way * x).a + texture(T, v - way * x).a);
      |    sum += 2. * w;
      |  }
      |  o = vec4(a / sum);
      |}""".stripMargin

  /** So high above the picture that all of the picture is below it. */
  private val NoWave: Wave = Wave(-1e6, 0, 1, 0, 0, 1, 0)

  /** The height of the wave of [[Wave]] at `x`. */
  val WaveCode: String =
    """uniform vec4 first;
      |uniform vec3 second;
      |float wave(float x) { return first.x + first.y * sin(x / first.z + first.w) + second.x * sin(x / second.y + second.z); }
      |""".stripMargin

  private val WaterVertex: String =
    """in vec2 a;
      |uniform vec2 R;
      |uniform float top;
      |out vec2 q;
      |void main() {
      |  q = vec2(a.x * R.x, mix(top, R.y, a.y));
      |  gl_Position = vec4(a.x * 2. - 1., 1. - q.y / R.y * 2., 0., 1.);
      |}""".stripMargin

  /** The shadow of a straight edge has a known curve, so the water needs no blurred picture. */
  private val WaterFragment: String =
    WaveCode +
      """in vec2 q;
        |out vec4 o;
        |uniform vec3 ink, foam, shadow;
        |uniform vec2 line;
        |uniform float dark;
        |void main() {
        |  float y = q.y - wave(q.x);
        |  vec3 c = mix(ink, foam, clamp(line.y * .5 + .5 - abs(y - line.x), 0., min(1., line.y)));
        |  float a = clamp(y + .5, 0., 1.);
        |  float x = (q.y - shadow.z - wave(q.x - shadow.y)) / (shadow.x * 1.41421);
        |  float e = x * x, f = sign(x) * sqrt(1. - exp(-e * (1.27324 + .147 * e) / (1. + .147 * e)));
        |  float d = dark * (.5 + .5 * f) * (1. - a);
        |  o = vec4(c * a + vec3(6., 6., 30.) / 255. * d, a + d);
        |}""".stripMargin

  private val SkyVertex: String =
    """in vec2 a;
      |uniform vec2 R;
      |uniform float bottom;
      |out float k;
      |void main() {
      |  k = a.y * (bottom + 40.) / bottom;
      |  gl_Position = vec4(a.x * 2. - 1., 1. - a.y * (bottom + 40.) / R.y * 2., 0., 1.);
      |}""".stripMargin

  private val SkyFragment: String =
    """in float k;
      |out vec4 o;
      |uniform vec3 c0, c1, c2, c3, c4;
      |uniform float steps;
      |void main() {
      |  float x = clamp(k, 0., 1.) * steps;
      |  vec3 c = mix(c0, c1, clamp(x, 0., 1.));
      |  if (x > 1.) c = mix(c1, c2, clamp(x - 1., 0., 1.));
      |  if (x > 2.) c = mix(c2, c3, clamp(x - 2., 0., 1.));
      |  if (x > 3.) c = mix(c3, c4, clamp(x - 3., 0., 1.));
      |  o = vec4(c, 1.);
      |}""".stripMargin

  private val CopyFragment: String =
    """in vec2 v;
      |out vec4 o;
      |uniform sampler2D T;
      |uniform float alpha;
      |uniform vec3 hole;
      |void main() {
      |  float k = hole.z < 0. ? 1. : clamp(length(gl_FragCoord.xy - hole.xy) - hole.z + .5, 0., 1.);
      |  o = texture(T, v) * alpha * k;
      |}""".stripMargin

  private val PlainFragment: String =
    """in vec2 v;
      |out vec4 o;
      |uniform sampler2D T, G;
      |uniform float lit;
      |void main() { o = vec4(texture(T, v).rgb + textureLod(G, v, 0.).rgb * lit, 1.); }""".stripMargin

  /** The stage on a canvas, or the reason why the browser cannot make it. `noise` makes the grain of the paper. */
  def make(canvas: dom.HTMLCanvasElement, noise: Gl => GlTexture): Either[String, Stage] =
    for {
      gl     <- Gl.of(canvas)
      sheet  <- Gl.program(
                  gl,
                  SheetVertex,
                  SheetFragment,
                  List("a"),
                  List("T", "S", "R", "mx", "my", "box", "shift", "alpha", "dark"),
                )
      blur   <- Gl.program(gl, Whole, BlurFragment, List("a"), List("T", "way", "sigma"))
      copy   <- Gl.program(gl, Whole, CopyFragment, List("a"), List("T", "alpha", "hole"))
      shapes <-
        Gl.program(
          gl,
          Shapes.Vertex,
          Shapes.Fragment,
          List("a", "middle", "side", "more", "color"),
          List("R", "first", "second")
        )
      water  <- Gl.program(
                  gl,
                  WaterVertex,
                  WaterFragment,
                  List("a"),
                  List("R", "top", "first", "second", "ink", "shadow", "dark", "foam", "line"),
                )
      sky    <-
        Gl.program(gl, SkyVertex, SkyFragment, List("a"), List("R", "bottom", "steps", "c0", "c1", "c2", "c3", "c4"))
      paper  <- Gl.program(gl, Whole, PaperShader.Fragment, List("a"), List("T", "N", "G", "lit", "px", "sun", "R"))
      plain  <- Gl.program(gl, Whole, PlainFragment, List("a"), List("T", "G", "lit"))
    } yield new Stage(
      gl,
      canvas,
      StagePrograms(sheet, blur, copy, shapes, water, sky, paper, plain),
      noise(gl)
    )
}
