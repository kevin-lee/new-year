package kevinlee.newyear.app

import cats.syntax.all.*
import kevinlee.newyear.card.CardStage
import kevinlee.newyear.i18n.{Language, SiteLanguage}
import kevinlee.newyear.model.{CardAddress, NewYearCard, Route}
import kevinlee.newyear.site.TrackedPage
import kevinlee.newyear.util.LanguageNames
import kevinlee.newyear.view.{Ids, Texts}

/** The decisions of the application, as pure functions. */
object Update {

  type Result = (Model, List[Effect])

  private def only(model: Model): Result = (model, Nil)

  /** The title of the browser tab. The Google tag sends it by itself when it starts, before it reads any command of the
    * page. So the title has no name until [[Msg.PageViewSent]]. After that, the tag sends the title of [[TrackedPage]].
    */
  def titleOf(model: Model): String = model.page match {
    case Page.Card(card, _) =>
      val texts = model.siteOf(card).texts
      if (model.titleHasName) Texts.tabTitleFor(texts, card) else texts.card.tabTitleForAnyone
    case Page.Ask(_) | Page.Share(_) => model.site.texts.form.title
  }

  /** The page for Google Analytics, with no names. */
  def trackedPageOf(page: Page): TrackedPage = page match {
    case Page.Ask(false) => TrackedPage.Form
    case Page.Ask(true) => TrackedPage.BrokenLink
    case Page.Share(_) => TrackedPage.Link
    case Page.Card(_, _) => TrackedPage.Card
  }

  private def pageView(model: Model): Effect = Effect.TrackPageView(model.base, trackedPageOf(model.page))

  /** Whether both are the same page for the visitor. The QR code of a link or a new moment of the card does not make a new page. */
  private def samePage(before: Page, now: Page): Boolean = (before, now) match {
    case (Page.Card(old, _), Page.Card(card, _)) => old === card
    case _ => trackedPageOf(before) === trackedPageOf(now)
  }

  /** What the application does once, when it starts. */
  def start(model: Model): List[Effect] = List(Effect.ShowSiteLanguage(model.shownSite), pageView(model))

  private def linkOf(model: Model, card: NewYearCard): SharedLink =
    SharedLink(
      card,
      CardAddress.AfterHash.of(model.base, card),
      OtherLink(CardAddress.InQuery.of(model.base, card), LinkCopy.Ready, CopyNumber.NoCopy),
      QrPicture.Drawing,
      LinkCopy.Ready,
      CopyNumber.NoCopy,
    )

  /** What the picture needs for the page of now. */
  private def pageEffects(model: Model): List[Effect] = List(
    Effect.SetTitle(titleOf(model)),
    Effect.ResetCard,
    Effect.ShowCard(model.messageLanguage, model.card),
  )

  private def linkOn(page: Page): Option[SharedLink] = page match {
    case Page.Share(link) => link.some
    case Page.Ask(_) | Page.Card(_, _) => none[SharedLink]
  }

  private def openRoute(model: Model, route: Route): Result = {
    // The form and the link have the same address. The sender who comes back from the card gets the link.
    val link    = route match {
      case Route.Home => model.preview.map(_.withNoCopy).orElse(linkOn(model.page))
      case Route.Card(_) | Route.BrokenCard => none[SharedLink]
    }
    // The Back button of the browser can change the page while the pop-up is open.
    val updated = model.copy(
      page = link.fold(Model.pageOf(route))(Page.Share.apply),
      builtWithOpen = false,
      languagePicker = none[LanguagePicker],
    )
    val back    = link.toList.flatMap { shared =>
      Effect.Focus(Ids.ShareTitle) :: Option.when(shared.qr === QrPicture.Drawing)(Effect.DrawQr(shared.url)).toList
    }
    (updated, pageEffects(updated) ++ back)
  }

  private def withForm(model: Model, form: CardForm): Result = {
    val updated = model.copy(form = form)
    val same    = updated.messageLanguage === model.messageLanguage
    val effects = if (same) Nil else List(Effect.ShowCard(updated.messageLanguage, none[NewYearCard]))
    (updated, effects)
  }

  /** The message in the form follows the language of the site, until the sender chooses a language for it. A card and a
    * link do not change, because their language is in the link, and the form of a link keeps the language too.
    */
  private def withSite(model: Model, site: SiteLanguage): Result = {
    val (next, effects) = withForm(model.copy(site = site), model.form.withSite(site.language))
    closingPicker(
      next,
      List(Effect.StoreSiteLanguage(site), Effect.SetTitle(titleOf(next))) ++ effects,
    )
  }

  /** After a choice, the browser closes the pop-up and then sends [[Msg.LanguagesClosed]]. */
  private def closingPicker(model: Model, effects: List[Effect]): Result = (
    model.copy(languagePicker = model.languagePicker.map(_.copy(chosen = true))),
    effects ++ model.languagePicker.as(Effect.HideDialog(Ids.LanguagesDialog)).toList,
  )

  /** The language that the pop-up shows as the one of now. */
  private def currentOf(model: Model, target: LanguageTarget): Language = target match {
    case LanguageTarget.Site => model.site.language
    case LanguageTarget.Message => model.form.language
  }

  /** The languages in the pop-up, with a new search or a new mark. */
  private def withPicker(model: Model)(change: LanguagePicker => LanguagePicker): Result =
    model.languagePicker.fold(only(model)) { picker =>
      val next = change(picker)
      (
        model.copy(languagePicker = next.some),
        next.marked.map(language => Effect.ScrollTo(Ids.messageLanguage(language))).toList,
      )
    }

  private def chooseLanguage(model: Model, language: Language): Result = {
    val (next, effects) = withForm(model, model.form.withChosen(language))
    closingPicker(next, effects)
  }

  /** Enter chooses the language with the mark. */
  private def chooseMarked(model: Model): Result =
    model.languagePicker.flatMap(picker => picker.marked.map(picker.target -> _)).fold(only(model)) {
      case (LanguageTarget.Site, language) => SiteLanguage.parse(language.code).fold(only(model))(withSite(model, _))
      case (LanguageTarget.Message, language) => chooseLanguage(model, language)
    }

  /** The focus after the pop-up with the languages closed. After a choice of the language of the message it goes to From, the
    * next input of the form, because Enter on the button would only open the pop-up again. In all other cases it goes back
    * to the button.
    */
  private def focusAfter(picker: LanguagePicker): Effect = picker.target match {
    case LanguageTarget.Site => Effect.Focus(Ids.SiteLanguage)
    case LanguageTarget.Message =>
      if (picker.chosen) Effect.FocusWhenDrawn(Ids.From) else Effect.Focus(Ids.MessageLanguage)
  }

  private def withLink(model: Model)(change: SharedLink => (SharedLink, List[Effect])): Result = model.page match {
    case Page.Share(link) =>
      val (next, effects) = change(link)
      (model.copy(page = Page.Share(next)), effects)
    case Page.Ask(_) | Page.Card(_, _) => only(model)
  }

  /** A copy of a link gets the next number. */
  private def withCopy(model: Model)(change: (SharedLink, CopyNumber) => (SharedLink, List[Effect])): Result = {
    val number = model.lastCopy.next
    withLink(model.copy(lastCopy = number))(change(_, number))
  }

  private def makeCard(model: Model): Result = model.form.card match {
    case Some(card) =>
      val link = linkOf(model, card)
      // The form keeps the names as the receiver will see them.
      (
        model.copy(page = Page.Share(link), form = CardForm.of(card)),
        List(
          Effect.DrawQr(link.url),
          Effect.Focus(Ids.ShareTitle)
        ),
      )
    case None =>
      val missing = if (model.form.sender.isEmpty) Ids.From else Ids.To
      (model.copy(form = model.form.copy(checked = true)), List(Effect.Focus(missing)))
  }

  /** A new letter has an empty canvas. */
  private def letterEffects(before: Model, now: Model): List[Effect] =
    now.letter.filterNot(card => before.letter.contains_(card)).map(card => Effect.DrawLetter(card.year)).toList

  /** The page gets the language, the direction and the fonts of the site when the language that shows changes. */
  private def siteEffects(before: Model, now: Model): List[Effect] =
    if (now.shownSite === before.shownSite) Nil else List(Effect.ShowSiteLanguage(now.shownSite))

  /** The form for the receiver of a card. The site and the new message start in the language of the card, because the receiver
    * understands it. The browser does not store it, because the receiver did not choose it. When the receiver comes back from
    * the form to the same card, the language that they chose there stays.
    */
  private def answer(model: Model): Model = {
    val site = if (model.answered === model.card) model.site else model.shownSite
    model.copy(site = site, answered = model.card, form = CardForm.empty(site.language))
  }

  /** The next model and the effects. A move to another page also sends a page view. The first address comes through
    * the router too, but it is the page of the first model, so only [[start]] sends its page view.
    */
  def apply(model: Model, msg: Msg): Result = {
    val (next, effects) = decide(model, msg)
    val views           = if (samePage(model.page, next.page)) Nil else List(pageView(next))
    (next, siteEffects(model, next) ++ effects ++ letterEffects(model, next) ++ views)
  }

  private def decide(model: Model, msg: Msg): Result = msg match {
    case Msg.NoOp => only(model)

    case Msg.CapabilitiesDetected(capabilities) =>
      val updated = model.copy(capabilities = capabilities.some)
      if (capabilities.webgl) (updated, List(Effect.MountPicture))
      else (updated.copy(picture = PictureState.Missing), List(Effect.EndLoading, Effect.SetTitle(titleOf(updated))))

    case Msg.PictureMounted =>
      val updated = model.copy(picture = PictureState.Ready)
      (updated, pageEffects(updated) :+ Effect.EndLoading)

    // The picture can also fail while the card plays. The letter has no moments, so the card goes back to its start.
    // The controls of the card leave the page with the focus, so the heading of the letter gets it.
    case Msg.PictureFailed =>
      val page    = model.page match {
        case Page.Card(card, _) => Page.Card(card, CardMoment.Start)
        case Page.Ask(_) | Page.Share(_) => model.page
      }
      val updated = model.copy(page = page, picture = PictureState.Missing)
      val focus   = model.picture match {
        case PictureState.Ready => updated.letter.as(Effect.FocusWhenFree(Ids.LetterTitle)).toList
        case PictureState.Loading | PictureState.Missing => Nil
      }
      (updated, List(Effect.ResetCard, Effect.EndLoading, Effect.SetTitle(titleOf(updated))) ++ focus)

    case Msg.RouteChanged(route) =>
      openRoute(model, route)

    case Msg.PageViewSent =>
      val updated = model.copy(titleHasName = true)
      if (model.titleHasName) only(model) else (updated, List(Effect.SetTitle(titleOf(updated))))

    case Msg.SiteLanguageChosen(site) => withSite(model, site)

    case Msg.FromTyped(text) => withForm(model, model.form.copy(from = text))
    case Msg.ToTyped(text) => withForm(model, model.form.copy(to = text))
    case Msg.WithoutNameSet(selected) => withForm(model, model.form.copy(withoutName = selected))
    case Msg.MessageLanguageChosen(language) => chooseLanguage(model, language)

    case Msg.OpenLanguages(target) =>
      val current = currentOf(model, target)
      (
        model.copy(languagePicker = LanguagePicker.start(target, current).some),
        List(Effect.ShowDialogAt(Ids.LanguagesDialog, Ids.messageLanguage(current))),
      )
    case Msg.LanguageSearched(query) =>
      withPicker(model)(picker =>
        picker.searched(query, LanguageNames.of(picker.target, model.site), currentOf(model, picker.target))
      )
    case Msg.LanguageMarkMoved(steps) =>
      withPicker(model)(picker => picker.moved(steps, LanguageNames.of(picker.target, model.site)))
    case Msg.MarkedLanguageChosen => chooseMarked(model)
    case Msg.CloseLanguages => (model, List(Effect.HideDialog(Ids.LanguagesDialog)))
    case Msg.LanguagesClosed =>
      model.languagePicker.fold(only(model)) { picker =>
        (model.copy(languagePicker = none[LanguagePicker]), List(focusAfter(picker)))
      }

    case Msg.GreetingChosen(greeting) => withForm(model, model.form.copy(greeting = greeting))
    case Msg.MakeCard => makeCard(model)

    case Msg.QrDrawn(url, picture) =>
      // The picture of an older link can arrive late.
      withLink(model)(link => (if (link.url === url) link.copy(qr = QrPicture.Ready(picture)) else link, Nil))

    case Msg.QrTooLong(url) =>
      withLink(model)(link => (if (link.url === url) link.copy(qr = QrPicture.TooLong) else link, Nil))

    case Msg.LinkCopied(result) =>
      withCopy(model) { (link, number) =>
        (link.copy(copy = result, copyNumber = number), List(Effect.ResetCopy(number)))
      }

    case Msg.OtherLinkCopied(result) =>
      withCopy(model) { (link, number) =>
        // After a refusal, the page shows the address, and it must stay there until the visitor copied it.
        val effects = result match {
          case LinkCopy.Copied => List(Effect.ResetCopy(number))
          case LinkCopy.Ready | LinkCopy.Selected => Nil
        }
        (link.copy(other = link.other.copy(copy = result, copyNumber = number)), effects)
      }

    case Msg.CopyTimeOver(number) => withLink(model)(link => (link.withCopyOver(number), Nil))

    case Msg.SaveQr => withLink(model)(link => (link, List(Effect.SaveQr(link.url))))
    case Msg.ShareLink =>
      withLink(model)(link =>
        (link, List(Effect.ShareLink(Texts.shareTitleFor(model.siteOf(link.card).texts, link.card), link.url)))
      )
    case Msg.VisitCard =>
      withLink(model.copy(sent = linkOn(model.page)))(link => (link, List(Effect.Go(Route.Card(link.card)))))

    case Msg.ChangeNames =>
      (model.copy(page = Page.Ask(broken = false)), List(Effect.Focus(Ids.From)))

    // The page changes with the first [[Msg.CardMoved]]. The focus goes from the rocket, which is no longer there, to Skip.
    case Msg.RocketTapped => (model, List(Effect.StartCard, Effect.FocusWhenDrawn(Ids.Skip)))
    case Msg.SkipCard => (model, List(Effect.SkipToSunrise))
    case Msg.WatchAgain => (model, List(Effect.ResetCard, Effect.FocusWhenDrawn(Ids.Rocket)))

    case Msg.CardMoved(moment) =>
      model.page match {
        case Page.Card(card, before) =>
          (
            model.copy(page = Page.Card(card, moment)),
            // Skip left the page with the focus, and the sunrise has no button. A new button is there only now.
            Option
              .when(moment.stage === CardStage.Ended && before.stage =!= CardStage.Ended)(
                Effect.FocusWhenFree(Ids.Again)
              )
              .toList,
          )
        case Page.Ask(_) | Page.Share(_) => only(model)
      }

    case Msg.SendYourOwn => (answer(model), List(Effect.Go(Route.Home)))
    case Msg.BackToLink => (model, List(Effect.Go(Route.Home)))

    case Msg.OpenBuiltWith => (model.copy(builtWithOpen = true), List(Effect.ShowDialog(Ids.BuiltWithDialog)))
    case Msg.CloseBuiltWith => (model, List(Effect.HideDialog(Ids.BuiltWithDialog)))
    // Only now the page can get the focus: while the dialog shows, the browser refuses it.
    case Msg.BuiltWithClosed =>
      if (model.builtWithOpen) (model.copy(builtWithOpen = false), List(Effect.Focus(Ids.BuiltWithButton)))
      else only(model)
  }

  /** Runs `msgs` one after the other. */
  def all(model: Model, msgs: List[Msg]): Result = msgs.foldLeft(only(model)) {
    case ((current, effects), msg) =>
      val (next, more) = apply(current, msg)
      (next, effects ++ more)
  }
}
