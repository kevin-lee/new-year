package kevinlee.newyear.sheet

/** Things that stay only while somebody uses them, each with the frame of its last use. */
final case class Recent[K, A](things: Map[K, Recent.Used[A]])

object Recent {

  final case class Used[A](thing: A, frame: Int)

  def empty[K, A]: Recent[K, A] = Recent(Map.empty[K, Used[A]])

  extension [K, A](recent: Recent[K, A]) {
    def all: List[A] = recent.things.values.map(_.thing).toList

    def find(key: K): Option[A] = recent.things.get(key).map(_.thing)

    /** Somebody uses `thing` in this frame. */
    def use(key: K, thing: A, frame: Int): Recent[K, A] = Recent(recent.things.updated(key, Used(thing, frame)))

    /** The things that nobody used in the last `frames` frames before `now`, and the other ones. */
    def dropOld(now: Int, frames: Int): (List[A], Recent[K, A]) = {
      val (old, kept) = recent.things.partition { case (_, used) => now - used.frame > frames }
      (old.values.map(_.thing).toList, Recent(kept))
    }
  }
}
