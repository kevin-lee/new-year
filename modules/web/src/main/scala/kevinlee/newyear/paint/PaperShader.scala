package kevinlee.newyear.paint

import kevinlee.newyear.card.Ease.*
import org.scalajs.dom.WebGLRenderingContext.*

import scala.scalajs.js.typedarray.{Float64Array, Int32Array, Uint8Array}

/** The last step of each picture. A shader gives the drawing its paper, then it adds the real light (the sparks and the sun)
  * on top of it.
  */
private[paint] object PaperShader {

  /** `T` is the drawing, `N` the noise of the paper and `G` the light. */
  val Fragment: String =
    """in vec2 v;
      |out vec4 o;
      |uniform sampler2D T, N, G;
      |uniform float lit, px, sun;
      |uniform vec2 R;
      |
      |float luma(vec3 c) { return dot(c, vec3(.3, .59, .11)); }
      |vec3 page(vec2 u) { return texture(T, u).rgb; }
      |
      |// The light with a soft edge. The smaller pictures of the texture make it soft.
      |vec3 soft(float k) {
      |  k += log2(px);
      |  vec2 h = exp2(k) * .8 / R;
      |  return (textureLod(G, v + h, k).rgb + textureLod(G, v - h, k).rgb
      |    + textureLod(G, v + vec2(h.x, -h.y), k).rgb + textureLod(G, v + vec2(-h.x, h.y), k).rgb) * .25;
      |}
      |
      |void main() {
      |  // The paper: rough edges, a light on the edges, and the grain.
      |  vec2 e = 1. / R, f = gl_FragCoord.xy / px;
      |  vec4 n1 = texture(N, f / 512.), n2 = texture(N, f / 150.);
      |  vec2 u = v + (n2.ga - .5) * e * px * 2.6, l = vec2(-.8, 1.) * e * px * 1.3;
      |  vec3 c = page(u);
      |  float k = luma(page(u - l)) - luma(page(u + l));
      |  c += clamp(-k, -.5, .5) * .2;
      |  float g = (n1.r - .5) * .1 + (n2.g - .5) * .1 + (texture(N, f / 64.).a - .5) * .07;
      |  c *= 1. + g;
      |  c += vec3(.018, .012, 0.);
      |  if (lit > 0.) {
      |    vec4 w = texture(G, v);
      |    vec3 s = w.rgb;
      |    vec3 b = soft(1.2) * .42 + soft(2.6) * .5 + soft(3.9) * .5 + soft(5.1) * .42 + soft(6.3) * .34;
      |    b *= lit;
      |    // A canvas adds faint dots to a soft glow. This takes them out.
      |    vec3 m = soft(2.4), r = s - m;
      |    s = m + r * smoothstep(.02, .07, length(r));
      |    s = max(s, 0.);
      |    s *= 1. + g * .9 * (1. - luma(s));
      |    if (sun > 0.) {
      |      c = c * (1. - w.a * .96) + s;
      |      c = 1. - (1. - clamp(c, 0., 1.)) * (1. - min(b, 1.));
      |    } else {
      |      c *= 1. + b * .8;
      |      vec3 q = 1. - exp(-(s + b * (.72 + g * 2.)) * 1.6);
      |      c = 1. - (1. - clamp(c, 0., 1.)) * (1. - q);
      |    }
      |  }
      |  vec2 q = v - .5;
      |  c *= 1. - dot(q, q) * .22;
      |  o = vec4(clamp(c, 0., 1.), 1.);
      |}""".stripMargin

  private val NoiseSize: Int = 512

  /** Runs `f` for each number from 0 to `n` (not included). It makes no objects, because the noise has 3 million steps and a
    * phone calculates it before the first picture.
    */
  private inline def times(n: Int)(inline f: Int => Unit): Unit = {
    @scala.annotation.tailrec
    def loop(i: Int): Unit = if (i < n) {
      f(i)
      loop(i + 1)
    } else ()
    loop(0)
  }

  /** A field of noise with no seams, from 0 to 1. Each octave has twice the points of the one before. */
  private def noise(columns: Int, rows: Int, octaves: Int, seed: Int, gain: Double): Float64Array = {
    val n     = NoiseSize
    val field = new Float64Array(n * n)
    val left  = new Int32Array(n)
    val right = new Int32Array(n)
    val share = new Float64Array(n)
    times(octaves) { k =>
      val across       = columns << k
      val along        = rows << k
      val dice         = Dice(seed + k * 31)
      val grid         = new Float64Array(across * along)
      times(across * along)(i => grid(i) = dice.roll())
      val amount       = math.pow(gain, k.toDouble)
      times(n) { x =>
        val fx = x.toDouble / n * across
        val x0 = fx.toInt
        left(x) = x0
        right(x) = (x0 + 1) % across
        share(x) = ease(fx - x0)
      }
      // First each row of the points in the full width, then the lines between 2 rows. So each step is short.
      val rowsOfPoints = new Float64Array(along * n)
      times(along) { row =>
        val points = row * across
        val start  = row * n
        times(n) { x =>
          val from = grid(points + left(x))
          rowsOfPoints(start + x) = from + (grid(points + right(x)) - from) * share(x)
        }
      }
      times(n) { y =>
        val fy     = y.toDouble / n * along
        val y0     = fy.toInt
        val a      = ease(fy - y0)
        val top    = y0 * n
        val bottom = (y0 + 1) % along * n
        val start  = y * n
        times(n) { x =>
          val upper = rowsOfPoints(top + x)
          field(start + x) = field(start + x) + amount * (upper + (rowsOfPoints(bottom + x) - upper) * a)
        }
      }
    }
    val range = new Float64Array(2)
    range(0) = field(0)
    range(1) = field(0)
    times(n * n) { i =>
      if (field(i) < range(0)) range(0) = field(i) else if (field(i) > range(1)) range(1) = field(i) else ()
    }
    val low   = range(0)
    val size  = range(1) - low
    times(n * n)(i => field(i) = (field(i) - low) / size)
    field
  }

  /** Fine grain, soft clouds, fibers and blots, one in each channel. */
  private def paperNoise(): Uint8Array = {
    val fields = List(
      noise(256, 256, 1, 1, 0.5),
      noise(4, 4, 5, 2, 0.5),
      noise(2, 40, 3, 3, 0.7),
      noise(10, 10, 4, 4, 0.6),
    )
    val data   = new Uint8Array(NoiseSize * NoiseSize * 4)
    fields.zipWithIndex.foreach {
      case (field, channel) =>
        times(field.length)(i => data(i * 4 + channel) = (255.0 * field(i)).toShort)
    }
    data
  }

  /** A texture for a stage with no paper. */
  def noNoise(gl: Gl): GlTexture = Gl.texture(gl, 1, 1, REPEAT, LINEAR)

  /** The noise of the paper on the graphics chip. */
  def noise(gl: Gl): GlTexture = {
    val made = Gl.texture(gl, NoiseSize, NoiseSize, REPEAT, LINEAR_MIPMAP_LINEAR)
    gl.pixelStorei(UNPACK_PREMULTIPLY_ALPHA_WEBGL, 0)
    gl.texImage2D(TEXTURE_2D, 0, RGBA, NoiseSize, NoiseSize, 0, RGBA, UNSIGNED_BYTE, paperNoise())
    gl.generateMipmap(TEXTURE_2D)
    made
  }
}
