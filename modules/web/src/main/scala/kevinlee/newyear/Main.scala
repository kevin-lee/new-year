package kevinlee.newyear

import cats.effect.IO
import cats.syntax.all.*
import kevinlee.newyear.app.*
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.model.{CardAddress, Route}
import kevinlee.newyear.paint.CardContent
import kevinlee.newyear.util.*
import kevinlee.newyear.view.{Ids, PageView}
import org.scalajs.dom as jsdom
import tyrian.*
import tyrian.classic.*
import tyrian.classic.syntax.*

import scala.concurrent.duration.*

/** The application. `Update` makes the decisions, and this object runs the effects in the browser. */
object Main extends TyrianIOApp[Msg, Model] {

  def main(args: Array[String]): Unit = {
    NewTabLinks.install()
    LinkCopier.install()
    EnterKey.install()
    VisibleHeight.install()
    CardPlayer.install()
    launch("app")
  }

  def router: Location => Msg =
    Routing.basic(
      internal => Msg.RouteChanged(Route.parse(internal)),
      _ => Msg.NoOp,
    )

  def init(flags: Map[String, String]): (Model, Cmd[IO, Msg]) = {
    val location = jsdom.window.location
    val model    =
      Model
        .initial(
          CardAddress.baseOf(location.origin, location.pathname),
          LanguageService.siteLanguage(),
          Route.parse(location.href),
        )
    (
      model,
      Cmd.Batch[IO, Msg](
        Cmd.Run(Browser.capabilities.map(Msg.CapabilitiesDetected.apply)),
        Cmd.Batch[IO, Msg](Update.start(model).map(run)),
      ),
    )
  }

  def update(model: Model): Msg => (Model, Cmd[IO, Msg]) = { msg =>
    val (next, effects) = Update(model, msg)
    (next, Cmd.Batch[IO, Msg](effects.map(run)))
  }

  def view(model: Model): Html[Msg] = PageView.view(model)

  def subscriptions(model: Model): Sub[IO, Msg] = Sub.Batch[IO, Msg](
    Sub.fromEvent[IO, jsdom.Event, Msg](CardPlayer.Moved, jsdom.document)(_ => Msg.CardMoved(CardPlayer.moment).some),
    Sub.fromEvent[IO, jsdom.Event, Msg](CardPlayer.Failed, jsdom.document)(_ => Msg.PictureFailed.some),
    Sub.fromEvent[IO, jsdom.CustomEvent, Msg](LinkCopier.Copied, jsdom.document)(copied(LinkCopy.Copied)),
    Sub.fromEvent[IO, jsdom.CustomEvent, Msg](LinkCopier.Selected, jsdom.document)(copied(LinkCopy.Selected)),
  )

  /** The event has the id of the input with the link. */
  private def copied(result: LinkCopy)(event: jsdom.CustomEvent): Option[Msg] = event.detail match {
    case Ids.OtherUrl => Msg.OtherLinkCopied(result).some
    case _ => Msg.LinkCopied(result).some
  }

  // --- the effects --------------------------------------------------------------------------------------

  private def quiet(run: IO[Unit]): Cmd[IO, Msg] = Cmd.Run(run.as(Msg.NoOp))

  private def run(effect: Effect): Cmd[IO, Msg] = effect match {
    case Effect.MountPicture => Cmd.Run(mountPicture)
    case Effect.EndLoading =>
      quiet(CardPlayer.getReady *> Browser.endLoading *> CardPlayer.getRestReady)
    case Effect.Go(route) =>
      Cmd.Batch[IO, Msg](Nav.pushUrl(Route.render(route)), Cmd.emit(Msg.RouteChanged(route)))
    case Effect.SetTitle(title) => quiet(Browser.setTitle(title))
    case Effect.ShowSiteLanguage(site) => quiet(LanguageService.show(site))
    case Effect.StoreSiteLanguage(site) => quiet(LanguageService.store(site))
    case Effect.TrackPageView(base, page) =>
      Cmd.Run(Browser.trackPageView(base, page).as(Msg.PageViewSent).handleError(_ => Msg.NoOp))
    case Effect.Focus(id) => quiet(Browser.focus(id))
    case Effect.FocusWhenDrawn(id) => quiet(Browser.focusWhenDrawn(id))
    case Effect.FocusWhenFree(id) => quiet(Browser.focusWhenFree(id))
    case Effect.ShowDialog(id) => quiet(Browser.showDialog(id))
    case Effect.ShowDialogAt(id, shown) => quiet(Browser.showDialog(id) *> Browser.scrollTo(shown))
    case Effect.ScrollTo(id) => quiet(Browser.scrollTo(id))
    case Effect.HideDialog(id) => quiet(Browser.hideDialog(id))
    case Effect.ShowCard(language, card) =>
      // The picture shows at once. When the fonts are there, it measures the letters again.
      val year = card.fold(CardYear.Latest)(_.year)
      quiet(
        CardPlayer.show(CardContent(language, year, card)) *>
          FontService.loadFor(language, card) *>
          CardPlayer.fontsReady
      )
    case Effect.StartCard => quiet(CardPlayer.start)
    case Effect.SkipToSunrise => quiet(CardPlayer.skip)
    case Effect.ResetCard => quiet(CardPlayer.reset)
    case Effect.DrawLetter(year) => quiet(LetterPicture.show(year))
    case Effect.DrawQr(url) =>
      Cmd.Run(QrCode.picture(url, QrCode.OnPage).map(_.fold(Msg.QrTooLong(url))(Msg.QrDrawn(url, _))))
    case Effect.SaveQr(url) =>
      quiet(QrCode.picture(url, QrCode.InFile).flatMap(_.traverse_(Browser.download("new-year-card-qr.png", _))))
    case Effect.ResetCopy => Cmd.Run(IO.sleep(1800.millis).as(Msg.LinkCopied(LinkCopy.Ready)))
    case Effect.ResetOtherCopy => Cmd.Run(IO.sleep(1800.millis).as(Msg.OtherLinkCopied(LinkCopy.Ready)))
    case Effect.ShareLink(title, url) => quiet(Browser.share(title, url))
  }

  /** The browser draws the first picture only with the fonts of the signs. */
  private val mountPicture: IO[Msg] =
    (FontService.loadSigns.timeoutTo(6.seconds, IO.unit) *> CardPlayer.mount)
      .as(Msg.PictureMounted)
      .handleErrorWith(error => IO.consoleForIO.errorln(error).as(Msg.PictureFailed))
}
