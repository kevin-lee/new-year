package kevinlee.newyear.card

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.newyear.card.Color.hex
import kevinlee.newyear.card.Ease.*

/** A kind of firework. `drag` and `gravity` move the stars, `trail` is the length of a trail in seconds, `embers` is the
  * number of embers of each star, `life` is in seconds, and `stars` is the number of stars.
  */
enum ShellKind(
  val drag: Double,
  val gravity: Double,
  val trail: Double,
  val embers: Int,
  val life: Double,
  val stars: Int,
) derives Eq,
      Show {
  case Peony extends ShellKind(2.9, 0.1, 0.16, 0, 1.9, 250)
  case Mum extends ShellKind(2.5, 0.12, 0.5, 6, 2.3, 190)
  case Willow extends ShellKind(1.75, 0.24, 1.15, 10, 3.4, 150)
  case Ring extends ShellKind(2.8, 0.1, 0.08, 3, 1.9, 84)
}

/** The part of a firework that a star belongs to. */
enum StarLayer derives Eq, Show {
  case Outer
  case Core
}

/** A star: its direction, its speed, its layer and a random number of its own. */
final case class Star(x: Double, y: Double, z: Double, speed: Double, layer: StarLayer, chance: Double) derives Eq, Show

/** A firework. `burst` is its time in seconds after the tap. `x` goes from -1 to 1, and `y` from 0 (the water) to 1 (the
  * top of the sky).
  */
final case class Shell(
  id: Int,
  burst: Double,
  x: Double,
  y: Double,
  size: Double,
  kind: ShellKind,
  color: Color,
  coreColor: Color,
  stars: Vector[Star],
)

/** The brightest light of the fireworks at a moment. */
final case class SkyGlow(strength: Double, color: Color) derives Eq, Show

/** The fireworks of Sydney. No firework has rays. */
object Fireworks {

  /** The shortest time between 2 bursts. So there are never more than 3 flashes in 1 second (WCAG 2.3.1). */
  val ShortestGap: Double = 0.4

  private val HashSize: Int = 8192

  private val hashes: Array[Double] = {
    val (_, numbers) = Mulberry32(77).take(HashSize)
    numbers.toArray
  }

  /** A random number from 0 to 1 that is always the same for `i`. */
  def hash(i: Int): Double = hashes(i & (HashSize - 1))

  private def ringStar(index: Int, tilt: Double, lean: Double, random: List[Double]): Option[Star] = random match {
    case List(place, speed, chance) =>
      val a = index.toDouble / ShellKind.Ring.stars.toDouble * Tau + place * 0.03
      val u = math.cos(a)
      val w = math.sin(a) * lean
      Star(
        u * math.cos(tilt) - w * math.sin(tilt),
        u * math.sin(tilt) + w * math.cos(tilt),
        math.sin(a) * 0.8,
        0.97 + speed * 0.06,
        StarLayer.Outer,
        chance,
      ).some
    case _ => none[Star]
  }

  private def ballStar(kind: ShellKind, index: Int, random: List[Double]): Option[Star] = random match {
    case List(height, turn, speed, chance) =>
      val z    = height * 2.0 - 1.0
      val a    = turn * Tau
      val q    = math.sqrt(1.0 - z * z)
      val core = (kind === ShellKind.Peony || kind === ShellKind.Mum) && index % 4 === 0
      val base = if (core) 0.42 else if (kind === ShellKind.Willow) 0.72 else 0.9
      Star(
        q * math.cos(a),
        z,
        q * math.sin(a),
        base + (speed - 0.5) * (if (core) 0.16 else 0.2),
        if (core) StarLayer.Core else StarLayer.Outer,
        chance,
      ).some
    case _ => none[Star]
  }

  private def starsOf(id: Int, kind: ShellKind): Vector[Star] = {
    val perStar      = if (kind === ShellKind.Ring) 3 else 4
    val (_, numbers) = Mulberry32(id * 97 + 5).take(2 + kind.stars * perStar)
    numbers match {
      case tilt :: lean :: rest =>
        rest
          .grouped(perStar)
          .zipWithIndex
          .flatMap {
            case (random, index) =>
              if (kind === ShellKind.Ring) ringStar(index, tilt * Tau, 0.35 + lean * 0.4, random)
              else ballStar(kind, index, random)
          }
          .toVector
      case _ => Vector.empty[Star]
    }
  }

  private def shell(
    id: Int,
    after: Double,
    x: Double,
    y: Double,
    size: Double,
    kind: ShellKind,
    color: Color,
    coreColor: Color,
  ): Shell = Shell(id, CardTime.Burst + after, x, y, size, kind, color, coreColor, starsOf(id, kind))

  val shells: Vector[Shell] = Vector(
    shell(0, 0.0, 0.06, 0.7, 1.35, ShellKind.Mum, hex("#ff8a24"), hex("#ffe2a0")),
    shell(1, 0.5, -0.55, 0.76, 0.95, ShellKind.Peony, hex("#ff4668"), hex("#ffd27a")),
    shell(2, 0.9, 0.6, 0.82, 1.0, ShellKind.Ring, hex("#5cc8ff"), hex("#ffffff")),
    shell(4, 1.3, 0.3, 0.7, 0.95, ShellKind.Peony, hex("#4fe0b0"), hex("#ffffff")),
    shell(5, 1.7, -0.08, 0.8, 1.6, ShellKind.Willow, hex("#ffa43c"), hex("#fff0c8")),
    shell(6, 2.1, 0.82, 0.86, 1.0, ShellKind.Willow, hex("#ff9c34"), hex("#ffe0a8")),
    shell(7, 2.5, -0.68, 0.84, 1.1, ShellKind.Willow, hex("#ff9c34"), hex("#ffe0a8")),
  )

  /** The place of a star `d` seconds after the burst, in units of the size of the firework. The air slows it down, then it
    * falls.
    */
  def flight(kind: ShellKind, star: Star, d: Double): (Double, Double) = {
    val e = 1.0 - math.exp(-kind.drag * d)
    val z = 1.0 / (1.0 - star.z * 0.14)
    (star.x * star.speed * e * z, -star.y * star.speed * e * z + kind.gravity * (d - e / kind.drag))
  }

  def glowOf(shell: Shell, t: Double): Double = {
    val d = t - shell.burst
    if (d <= 0.0 || d > shell.kind.life) 0.0
    else math.min(1.0, d / 0.1) * math.exp(-d * 1.35) * math.min(1.2, shell.size)
  }

  /** The light on the buildings. */
  def glowAt(t: Double): SkyGlow =
    shells.foldLeft(SkyGlow(0.0, hex("#ff9a3c"))) { (best, shell) =>
      val now = glowOf(shell, t)
      if (now > best.strength) SkyGlow(math.min(1.0, now), shell.color) else best
    }

  /** The waterfall of sparks at the bridge, from 0 to 1. */
  def waterfall(t: Double): Double =
    seg(t, CardTime.Burst + 1.2, CardTime.Burst + 2.0) *
      (1.0 - seg(t, CardTime.Seoul - 0.6, CardTime.Seoul + 0.6))
}
