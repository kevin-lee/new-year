package kevinlee.newyear.card

/** The curves of the movements. `k` goes from 0 to 1. */
object Ease {

  val Tau: Double = math.Pi * 2.0

  def clamp(x: Double, low: Double, high: Double): Double = math.min(high, math.max(low, x))

  /** `x`, but not below 0 and not above 1. */
  def unit(x: Double): Double = clamp(x, 0.0, 1.0)

  def lerp(a: Double, b: Double, k: Double): Double = a + (b - a) * k

  /** How far `t` is on the way from `from` to `to`: 0 before it and 1 after it. */
  def seg(t: Double, from: Double, to: Double): Double = unit((t - from) / (to - from))

  /** Slow at both ends. */
  def ease(k: Double): Double = k * k * (3.0 - 2.0 * k)

  /** Slower at both ends than [[ease]]. */
  def inOut(k: Double): Double = if (k < 0.5) 4.0 * k * k * k else 1.0 - math.pow(-2.0 * k + 2.0, 3.0) / 2.0

  /** Fast at the start and slow at the end. */
  def out(k: Double): Double = 1.0 - math.pow(1.0 - k, 3.0)
}
