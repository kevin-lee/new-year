package kevinlee.newyear.card

/** The random numbers of the approved mock-up (the generator "mulberry32"). With the same seeds, each star, window and
  * cloud of the card gets the same place as in the mock-up.
  */
final case class Mulberry32(state: Int)

object Mulberry32 {

  private val Step: Int = 0x6d2b79f5

  /** 2 to the power of 32, as the number of values of 32 bits. */
  private val Values: Double = 4294967296.0

  /** The state after `state`. */
  def following(state: Int): Int = state + Step

  /** The number of a state, from 0 (included) to 1 (not included). It has no `Long`, because a `Long` is slow in a browser. */
  def numberOf(state: Int): Double = {
    val t     = (state ^ (state >>> 15)) * (1 | state)
    val mixed = (t + ((t ^ (t >>> 7)) * (61 | t))) ^ t
    val bits  = mixed ^ (mixed >>> 14)
    (if (bits < 0) bits.toDouble + Values else bits.toDouble) / Values
  }

  extension (rng: Mulberry32) {

    /** The next generator, and a number from 0 (included) to 1 (not included). */
    def next: (Mulberry32, Double) = {
      val state = following(rng.state)
      (Mulberry32(state), numberOf(state))
    }

    /** `count` numbers, and the generator after them. */
    def take(count: Int): (Mulberry32, List[Double]) = {
      val (last, numbers) = (0 until count).foldLeft((rng, List.empty[Double])) {
        case ((current, acc), _) =>
          val (following, number) = current.next
          (following, number :: acc)
      }
      (last, numbers.reverse)
    }
  }
}
