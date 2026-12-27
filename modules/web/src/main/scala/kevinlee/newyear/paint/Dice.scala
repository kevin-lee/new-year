package kevinlee.newyear.paint

import kevinlee.newyear.card.Mulberry32

/** The random numbers of the drawing, as a thing that gives the next number on each call. With the same seed it always gives
  * the same numbers, so a picture depends only on the time. The pure generator is [[Mulberry32]].
  */
final private[paint] class Dice(seed: Int) {

  private var state: Int = seed // scalafix:ok DisableSyntax.var

  /** The next number, from 0 (included) to 1 (not included). */
  def roll(): Double = {
    state = Mulberry32.following(state)
    Mulberry32.numberOf(state)
  }
}
