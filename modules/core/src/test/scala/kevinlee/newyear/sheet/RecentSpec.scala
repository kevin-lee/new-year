package kevinlee.newyear.sheet

import hedgehog.*
import hedgehog.runner.*

object RecentSpec extends Properties {

  override def tests: List[Test] = List(
    property("a thing stays while its last use is not older than the limit", limit),
    property("each thing is either kept or old, and never both", allThere),
    property("a new use of a thing keeps it", usedAgain),
    example("with no things, nothing is old", nothing),
  )

  private val genUses: Gen[List[(Int, Int)]] = (for {
    key   <- Gen.int(Range.linear(0, 20))
    frame <- Gen.int(Range.linear(0, 1000))
  } yield (key, frame)).list(Range.linear(0, 50))

  private val genLimit: Gen[Int] = Gen.int(Range.linear(0, 300))

  /** The uses come in the order of their frames. The thing of a key is its text. */
  private def after(uses: List[(Int, Int)]): Recent[Int, String] =
    uses.sortBy { case (_, frame) => frame }.foldLeft(Recent.empty[Int, String]) {
      case (recent, (key, frame)) => recent.use(key, key.toString, frame)
    }

  private def lastUses(uses: List[(Int, Int)]): Map[Int, Int] =
    uses.groupMapReduce { case (key, _) => key } { case (_, frame) => frame }(math.max(_, _))

  def limit: Property =
    for {
      uses   <- genUses.log("uses")
      frames <- genLimit.log("frames")
    } yield {
      val (_, kept) = after(uses).dropOld(1000, frames)
      Result.all(lastUses(uses).toList.map {
        case (key, last) => kept.find(key) ==== Option.when(1000 - last <= frames)(key.toString)
      })
    }

  def allThere: Property =
    for {
      uses   <- genUses.log("uses")
      frames <- genLimit.log("frames")
    } yield {
      val before      = after(uses)
      val (old, kept) = before.dropOld(1000, frames)
      (old ++ kept.all).sorted ==== before.all.sorted
    }

  def usedAgain: Property =
    for {
      uses   <- genUses.log("uses")
      frames <- genLimit.log("frames")
      key    <- Gen.int(Range.linear(0, 20)).log("key")
    } yield {
      val (_, kept) = after(uses).use(key, "again", 1000).dropOld(1000 + frames, frames)
      kept.find(key) ==== Some("again")
    }

  def nothing: Result = {
    val (old, kept) = Recent.empty[Int, String].dropOld(1000, 0)
    Result.all(List(old ==== Nil, kept.all ==== Nil))
  }
}
