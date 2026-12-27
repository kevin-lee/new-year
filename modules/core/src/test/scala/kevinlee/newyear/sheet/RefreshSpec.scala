package kevinlee.newyear.sheet

import hedgehog.*
import hedgehog.runner.*

object RefreshSpec extends Properties {

  override def tests: List[Test] = List(
    property("a still sheet is fine at any time", still),
    example("a new state needs a new picture at once", state),
    example("a small change of a state can wait, and a large one cannot", near),
    example("a slow change can always wait", slow),
    example("after Watch again, a picture from later gets a new one", again),
    example("a sheet that always changes is drawn in each frame", always),
    example("a closer camera needs a sharper picture, and it can wait", zoom),
    example("a picture of the whole sheet is good at each place", whole),
    example("a picture that does not cover the screen any more is wrong", cover),
  )

  private val screen: Area                   = Area(0, 0, 100, 200)
  private def drawn(refresh: Refresh): Drawn = Drawn(refresh, 10.0, Affine.Identity, screen.grown(8.0), whole = false)
  private def later(refresh: Refresh, at: Double) =
    Refresh.need(drawn(refresh), refresh, at, Affine.Identity, screen)
  private def placed(place: Affine, wanted: Area) =
    Refresh.need(drawn(Refresh.Still), Refresh.Still, 10.0, place, wanted)

  def still: Property =
    for {
      at <- Gen.double(Range.linearFrac(0.0, 1000.0)).log("at")
    } yield later(Refresh.Still, at) ==== Need.Fine

  def state: Result =
    Refresh.need(drawn(Refresh.When(1)), Refresh.When(2), 10.0, Affine.Identity, screen) ==== Need.Now

  def near: Result = {
    def changed(state: Double): Need =
      Refresh.need(drawn(Refresh.Near(1, 5)), Refresh.Near(state, 5), 10.0, Affine.Identity, screen)
    Result.all(List(changed(1) ==== Need.Fine, changed(2) ==== Need.Soon, changed(6) ==== Need.Now))
  }

  def slow: Result = Result.all(
    List(
      later(Refresh.Every(0.1), 10.05) ==== Need.Fine,
      later(Refresh.Every(0.1), 10.15) ==== Need.Soon,
      later(Refresh.Every(0.1), 10.5) ==== Need.Soon,
    )
  )

  def again: Result = later(Refresh.Every(0.1), 2.0) ==== Need.Soon

  def always: Result = later(Refresh.Always, 10.0) ==== Need.Now

  def zoom: Result = Result.all(
    List(
      placed(Affine.scaled(1.01, 1.01), screen) ==== Need.Fine,
      placed(Affine.scaled(1.2, 1.2), screen) ==== Need.Soon,
      placed(Affine.scaled(4.0, 4.0), screen) ==== Need.Soon,
      placed(Affine.scaled(0.4, 0.4), Area(0, 0, 40, 80)) ==== Need.Now,
    )
  )

  def whole: Result =
    Refresh.need(
      drawn(Refresh.Still).copy(whole = true),
      Refresh.Still,
      10.0,
      Affine.moved(30, 0).turn(1.0),
      screen,
    ) ==== Need.Fine

  def cover: Result = Result.all(
    List(
      placed(Affine.moved(5, 0), screen) ==== Need.Fine,
      placed(Affine.moved(8.5, 0), screen) ==== Need.Soon,
      placed(Affine.moved(30, 0), screen) ==== Need.Now,
    )
  )
}
