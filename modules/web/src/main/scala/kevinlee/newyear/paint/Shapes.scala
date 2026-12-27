package kevinlee.newyear.paint

import cats.syntax.all.*
import kevinlee.newyear.card.Color
import kevinlee.newyear.sheet.Affine

import scala.collection.mutable
import scala.scalajs.js.typedarray.Float32Array

/** Simple shapes that the graphics chip draws itself: discs, bars, rings and soft lights. Thousands of them need only 1
  * command, so the sparks and the snow are of this kind. `place` goes from the units of the shapes to pixels, and it must
  * keep circles round.
  */
final private[paint] class Shapes(place: Affine) {

  private val size: Double = place.size

  // The numbers go directly into the memory of the graphics chip, because 1000 sparks have 13000 numbers.
  // scalafix:off DisableSyntax.var
  private var numbers: Float32Array = new Float32Array(Shapes.Numbers * 64)
  private var length: Int           = 0

  /** The color of the last shape. The next one often has the same. */
  private var last: Color       = Color.White
  private var rgb: Array[Float] = Array(1.0f, 1.0f, 1.0f)
  // scalafix:on DisableSyntax.var

  def isEmpty: Boolean     = length === 0
  def count: Int           = length / Shapes.Numbers
  def values: Float32Array = numbers.subarray(0, length)

  private def add(
    kind: Double,
    x: Double,
    y: Double,
    ax: Double,
    ay: Double,
    ry: Double,
    p: Double,
    q: Double,
    r: Double,
    color: Color,
    a: Double,
  ): Unit = {
    if (length + Shapes.Numbers > numbers.length) {
      val larger = new Float32Array(numbers.length * 2)
      larger.set(numbers)
      numbers = larger
    } else ()
    if (color === last) ()
    else {
      last = color
      rgb = Shapes.channels(color)
    }
    val i = length
    numbers(i) = place.x(x, y).toFloat
    numbers(i + 1) = place.y(x, y).toFloat
    numbers(i + 2) = (place.a * ax + place.c * ay).toFloat
    numbers(i + 3) = (place.b * ax + place.d * ay).toFloat
    numbers(i + 4) = (ry * size).toFloat
    numbers(i + 5) = kind.toFloat
    numbers(i + 6) = p.toFloat
    numbers(i + 7) = q.toFloat
    numbers(i + 8) = r.toFloat
    numbers(i + 9) = rgb(0)
    numbers(i + 10) = rgb(1)
    numbers(i + 11) = rgb(2)
    numbers(i + 12) = a.toFloat
    length = i + Shapes.Numbers
  }

  def disc(x: Double, y: Double, radius: Double, color: Color, a: Double): Unit = oval(x, y, radius, radius, color, a)

  def oval(x: Double, y: Double, rx: Double, ry: Double, color: Color, a: Double): Unit =
    if (rx <= 0.0 || a <= 0.0) () else add(0, x, y, rx, 0, ry, 0, 0, 0, color, a)

  /** An oval that is turned by `angle`. */
  def leaf(x: Double, y: Double, rx: Double, ry: Double, angle: Double, color: Color, a: Double): Unit =
    add(0, x, y, rx * math.cos(angle), rx * math.sin(angle), ry, 0, 0, 0, color, a)

  /** A disc whose edge goes away over `blur` units, for a shadow. */
  def shade(x: Double, y: Double, radius: Double, blur: Double, color: Color, a: Double): Unit =
    add(1, x, y, radius + blur, 0, radius + blur, blur / (radius + blur), 0, 0, color, a)

  /** A line with a width. Its ends are round, or straight. */
  def line(
    x0: Double,
    y0: Double,
    x1: Double,
    y1: Double,
    width: Double,
    round: Boolean,
    color: Color,
    a: Double
  ): Unit = {
    val h  = width / 2.0
    val dx = (x1 - x0) / 2.0
    val dy = (y1 - y0) / 2.0
    val l  = math.sqrt(dx * dx + dy * dy)
    val k  = if (l > 1e-9) (l + (if (round) h else 0.0)) / l else 1.0
    if (l > 1e-9) add(2, x0 + dx, y0 + dy, dx * k, dy * k, h, if (round) 1 else 0, 0, 0, color, a)
    else if (round) disc(x0, y0, h, color, a)
    else ()
  }

  /** A bar with straight sides. `x` and `y` are its left top corner. */
  def bar(x: Double, y: Double, w: Double, h: Double, round: Double, color: Color, a: Double): Unit =
    add(
      2,
      x + w / 2.0,
      y + h / 2.0,
      w / 2.0,
      0,
      h / 2.0,
      math.min(1.0, round / math.max(1e-9, h / 2.0)),
      0,
      0,
      color,
      a
    )

  /** A ring. With `on` above 0 it has dashes of the length `on` with a space of the length `off`. */
  def ring(
    x: Double,
    y: Double,
    radius: Double,
    width: Double,
    on: Double,
    off: Double,
    color: Color,
    a: Double
  ): Unit = {
    val outer = radius + width / 2.0
    if (radius <= 0.0 || a <= 0.0) () else add(3, x, y, outer, 0, outer, width * size, on * size, off * size, color, a)
  }

  /** A soft light: `a` in the middle and nothing at the edge. A larger `power` makes it fall faster. */
  def soft(x: Double, y: Double, rx: Double, ry: Double, color: Color, a: Double, power: Double): Unit =
    if (a <= 0.004) () else add(4, x, y, rx, 0, ry, power, 0, 0, color, a)

  /** A star with 4 points. */
  def star(x: Double, y: Double, radius: Double, color: Color, a: Double): Unit =
    if (a <= 0.0) () else add(5, x, y, radius, 0, radius, 0, 0, 0, color, a)
}

private[paint] object Shapes {

  /** How many numbers a shape has. */
  val Numbers: Int = 13

  /** The colors of before as numbers from 0 to 1, because it takes long to read a text for each spark. */
  private val known: mutable.HashMap[Color, Array[Float]] = mutable.HashMap.empty

  private def channels(color: Color): Array[Float] = {
    if (known.size > 4000) known.clear() else ()
    known.getOrElseUpdate(
      color, {
        val (r, g, b) = color.channels
        Array(r / 255.0f, g / 255.0f, b / 255.0f)
      },
    )
  }

  /** For each instance: the middle and the long axis, then the half of the other side and the kind, then the numbers of the
    * kind, then the color.
    */
  val Vertex: String =
    """in vec2 a;
      |in vec4 middle;
      |in vec2 side;
      |in vec3 more;
      |in vec4 color;
      |uniform vec2 R;
      |out vec2 q;
      |out vec2 page;
      |flat out vec2 r;
      |flat out float kind;
      |flat out vec3 p;
      |flat out vec4 ink;
      |void main() {
      |  float l = max(length(middle.zw), 1e-4);
      |  vec2 u = middle.zw / l, w = vec2(-u.y, u.x);
      |  r = vec2(l, side.x);
      |  q = (a * 2. - 1.) * (r + 1.);
      |  kind = side.y; p = more; ink = color;
      |  vec2 at = middle.xy + u * q.x + w * q.y;
      |  page = at;
      |  gl_Position = vec4(at.x / R.x * 2. - 1., 1. - at.y / R.y * 2., 0., 1.);
      |}""".stripMargin

  val Fragment: String =
    Stage.WaveCode + """in vec2 q;
      |in vec2 page;
      |flat in vec2 r;
      |flat in float kind;
      |flat in vec3 p;
      |flat in vec4 ink;
      |out vec4 o;
      |// How far a point is outside of an oval, in pixels.
      |float oval() {
      |  vec2 e = max(r, vec2(.01));
      |  float k = length(q / e), g = length(q / (e * e));
      |  return k < 1e-3 ? -min(e.x, e.y) : (k - 1.) * k / max(g, 1e-6);
      |}
      |void main() {
      |  float a;
      |  if (kind < .5) {
      |    // A thing that is thinner than a pixel is paler.
      |    a = clamp(.5 - oval(), 0., min(1., 2. * min(r.x, r.y)));
      |  } else if (kind < 1.5) {
      |    a = 1. - smoothstep(1. - 2. * p.x, 1., length(q / r));
      |  } else if (kind < 2.5) {
      |    float k = p.x * r.y;
      |    vec2 e = abs(q) - r + k;
      |    float d = length(max(e, 0.)) + min(max(e.x, e.y), 0.) - k;
      |    a = clamp(.5 - d, 0., min(1., 2. * min(r.x, r.y)));
      |  } else if (kind < 3.5) {
      |    float l = length(q), m = r.x - p.x * .5;
      |    a = clamp(.5 + p.x * .5 - abs(l - m), 0., min(1., p.x));
      |    if (p.y > 0.) {
      |      float t = atan(q.y, q.x);
      |      if (t < 0.) t += 6.2831853;
      |      float s = mod(t * m, p.y + p.z);
      |      a *= clamp(min(s, p.y - s) + .5, 0., 1.);
      |    }
      |  } else if (kind > 4.5) {
      |    vec2 e = abs(q);
      |    if (e.y > e.x) e = e.yx;
      |    a = clamp(.5 - dot(e - vec2(r.x, 0.), vec2(.26, .966)), 0., 1.);
      |  } else {
      |    a = pow(max(0., 1. - length(q / r)), p.x);
      |  }
      |  a *= ink.a;
      |  if (first.x > -1e5) a *= clamp(page.y - wave(page.x) + .5, 0., 1.);
      |  o = vec4(ink.rgb * a, a);
      |}""".stripMargin
}
