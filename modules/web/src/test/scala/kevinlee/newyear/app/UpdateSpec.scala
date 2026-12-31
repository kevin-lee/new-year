package kevinlee.newyear.app

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.card.{CardStage, CardTime, CardYear}
import kevinlee.newyear.i18n.{Language, Languages, SiteLanguage}
import kevinlee.newyear.model.{NewYearCard, PersonName, Receiver, Route}
import kevinlee.newyear.site.TrackedPage
import kevinlee.newyear.view.{Ids, Texts}

object UpdateSpec extends Properties {

  override def tests: List[Test] = List(
    property("the names and the greeting of the form come back from the link", makesCard),
    example("a name typed with separate accents or Korean letters gives the same link", composedNames),
    example("a card with no receiver is for anyone", noReceiver),
    example("an empty sender keeps the form, shows what is missing and moves the focus there", missingSender),
    example("a sender with no name in To must choose a card with no name", missingReceiver),
    example("a name with no visible character is missing in From and in To", invisibleNames),
    example("a card with no name keeps the typed name for later", withoutName),
    example(
      "the picture changes with the language of the message, and not with each letter of a name",
      pictureFollowsLanguage
    ),
    example("the picture of an older link does not replace the picture of the new link", lateQr),
    example("back at the link, the browser draws the QR code only when it is missing", drawsQrOnce),
    example("a link that is too long for a QR code has no code, and an older link does not change it", tooLongForQr),
    example("a link opens the card, and the rocket waits", opensCard),
    example("a broken link shows the form with a notice", brokenLink),
    example("the tap starts the card, and Skip goes to the sunrise", playsCard),
    example("the page follows the moments of the card", followsMoments),
    example("at the end of the card, Watch again gets the focus once, when no control has it", focusAtEnd),
    example("Watch again goes back to the rocket", watchAgain),
    example("another card starts with its own rocket", otherCard),
    example("only the loading screen shows until the picture is there or failed", loadingScreen),
    example("a picture that fails while the card plays stops the card and shows the letter", failsLater),
    example(
      "a letter that takes the place of the card gets the focus, when no control has it",
      focusOnLetter
    ),
    example("each new letter gets its picture once, and the other pages get none", drawsLetter),
    example("the sender comes back from the card to the same link", backToLink),
    example("Send your own starts with an empty form", sendYourOwn),
    example("the button of the link shows the result of the copy, and gets its text back", copyLink),
    example("the link for LinkedIn and Discord is another link to the same card", otherLink),
    example("each link shows the result of its own copy", otherLinkCopy),
    example("a refused copy of the other link stays, and coming back from the card ends it", otherLinkRefused),
    example("the timer of an older copy does not end the text of a newer copy", secondCopy),
    example("the timer of one link does not change the other link", timersOfBothLinks),
    example("the timer of an older link does not change a new link", timerOfOldLink),
    example("the timer of an older copy does not hide the address after a refusal", timerAfterRefusal),
    property("only the timer of the last copy of a link ends its text", onlyLastTimer),
    example("each move to another page sends 1 page view, and a new moment sends none", pageViews),
    property("no page view has a name, and no title before the first one", privatePageViews),
    example("the message follows the language of the site until the sender chooses another one", messageFollows),
    example("the language of a card stays the one of its link", cardKeepsLanguage),
    example("a card that a person opens shows the site in the language of the card", cardShowsSite),
    example("the sender gets the own language of the site back after a look at the card", senderLanguageComesBack),
    example("the form after a card starts in the language of the card", formAfterCard),
    example("a language that the receiver chose after a card stays, until another card comes", receiverChoiceStays),
    example("after a choice of the language of the message, From has the focus", afterMessageLanguage),
    example("the search of the pop-up changes the language of the site too", siteLanguagePopUp),
    example("the title of the browser gets the name after the Google tag is ready", titleGetsName),
    example("the pop-ups open as dialogs, and the focus goes back when they close", popUps),
    example("a move to another page closes the pop-ups", popUpOnOtherPage),
  )

  private val base: String       = "https://new-year.kevinly.dev/"
  private val site: SiteLanguage = Languages.English
  private val english: Language  = site.language
  private val home: Model        = Model.initial(base, site, Route.Home)
  private val card: NewYearCard  = cardFor("Emma")
  private val opened: Model      = Model.initial(base, site, Route.Card(card))

  private def cardFor(to: String): NewYearCard = NewYearCard(
    PersonName.unsafeFrom("Noah"),
    Receiver(PersonName.unsafeFrom(to), english.defaultGreeting).some,
    english,
    CardYear.Year2027,
  )

  private def after(model: Model, msgs: Msg*): Model = {
    val (last, _) = Update.all(model, msgs.toList)
    last
  }

  private def effects(model: Model, msgs: Msg*): List[Effect] = {
    val (_, found) = Update.all(model, msgs.toList)
    found
  }

  private def linkOf(model: Model): Option[SharedLink] = model.page match {
    case Page.Share(link) => link.some
    case Page.Ask(_) | Page.Card(_, _) => none[SharedLink]
  }

  private def linkFor(from: String, to: String): Option[SharedLink] =
    linkOf(after(home, Msg.FromTyped(from), Msg.ToTyped(to), Msg.MakeCard))

  def makesCard: Property =
    for {
      from     <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).forAll
      to       <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).forAll
      greeting <- Gen.elementUnsafe(english.message.greetings.toList).forAll
      link = linkOf(
               after(home, Msg.FromTyped(from), Msg.ToTyped(to), Msg.GreetingChosen(greeting), Msg.MakeCard)
             )
    } yield link.map(found => Route.parse(found.url)) ==== Some(
      Route.Card(
        NewYearCard(
          PersonName.unsafeFrom(from),
          Receiver(PersonName.unsafeFrom(to), greeting).some,
          english,
          CardYear.Latest,
        )
      )
    )

  def composedNames: Result = Result.all(
    List(
      linkFor("Jose\u0301", "Emma").map(_.url) ==== linkFor("José", "Emma").map(_.url),
      linkFor("\u1112\u1161\u11ab", "Emma").map(_.url) ==== linkFor("한", "Emma").map(_.url),
      Result.assert(linkFor("José", "Emma").isDefined),
    )
  )

  def noReceiver: Result =
    linkOf(after(home, Msg.FromTyped("Noah"), Msg.WithoutNameSet(true), Msg.MakeCard)).map(_.card.to) ==== Some(None)

  def missingSender: Result = {
    val (model, found) = Update.all(home, List(Msg.ToTyped("Emma"), Msg.MakeCard))
    Result.all(
      List(
        model.page ==== Page.Ask(false),
        model.form.checked ==== true,
        found.lastOption ==== Some(Effect.Focus(Ids.From))
      )
    )
  }

  def missingReceiver: Result = {
    val (model, found) = Update.all(home, List(Msg.FromTyped("Noah"), Msg.MakeCard))
    Result.all(
      List(
        model.form.receiverMissing ==== true,
        found.lastOption ==== Some(Effect.Focus(Ids.To)),
        after(model, Msg.WithoutNameSet(true)).form.receiverMissing ==== false,
      )
    )
  }

  def invisibleNames: Result = Result.all(
    List("\u200B", "\u2060", "\u3164").flatMap { typed =>
      val (noSender, toFrom) = Update.all(home, List(Msg.FromTyped(typed), Msg.ToTyped("Emma"), Msg.MakeCard))
      val (noReceiver, toTo) = Update.all(home, List(Msg.FromTyped("Noah"), Msg.ToTyped(typed), Msg.MakeCard))
      List(
        noSender.page ==== Page.Ask(false),
        noSender.form.sender ==== None,
        toFrom.lastOption ==== Some(Effect.Focus(Ids.From)),
        noReceiver.page ==== Page.Ask(false),
        noReceiver.form.receiverMissing ==== true,
        toTo.lastOption ==== Some(Effect.Focus(Ids.To)),
      )
    }
  )

  def withoutName: Result = {
    val (model, found) = Update.all(home, List(Msg.ToTyped("Emma"), Msg.WithoutNameSet(true)))
    Result.all(
      List(
        model.form.to ==== "Emma",
        model.form.receiver ==== None,
        found ==== Nil,
        after(model, Msg.WithoutNameSet(false)).form.receiver ==== Some(PersonName.unsafeFrom("Emma")),
      )
    )
  }

  def pictureFollowsLanguage: Result = inKorean { korean =>
    Result.all(
      List(
        effects(home, Msg.ToTyped("Emma"), Msg.FromTyped("Noah")) ==== Nil,
        effects(home, Msg.MessageLanguageChosen(korean.language)) ==== List(Effect.ShowCard(korean.language, None)),
      )
    )
  }

  def lateQr: Result = {
    val model = after(home, Msg.FromTyped("Noah"), Msg.ToTyped("Emma"), Msg.MakeCard, Msg.QrDrawn("old", "old picture"))
    val url   = linkOf(model).fold("")(_.url)
    Result.all(
      List(
        linkOf(model).map(_.qr) ==== Some(QrPicture.Drawing),
        linkOf(after(model, Msg.QrDrawn(url, "picture"))).map(_.qr) ==== Some(QrPicture.Ready("picture")),
      )
    )
  }

  def tooLongForQr: Result = {
    val (model, found) = Update.all(shared, List(Msg.QrTooLong(sharedUrl)))
    val changed        = after(model, Msg.ChangeNames, Msg.FromTyped("Noah"), Msg.ToTyped("Emma"), Msg.MakeCard)
    Result.all(
      List(
        linkOf(model).map(_.qr) ==== Some(QrPicture.TooLong),
        linkOf(model).map(_.url) ==== Some(sharedUrl),
        found ==== Nil,
        linkOf(after(shared, Msg.QrTooLong("old"))).map(_.qr) ==== Some(QrPicture.Drawing),
        // A new link starts again.
        linkOf(changed).map(_.qr) ==== Some(QrPicture.Drawing),
      )
    )
  }

  /** The effects that draw a QR code when the sender comes back from the card, after `msgs` on the page with the link. */
  private def drawsAfterBack(msgs: Msg*): List[Effect] = {
    val looking = after(shared, (msgs.toList ++ List(Msg.VisitCard, Msg.RouteChanged(Route.Card(card))))*)
    effects(looking, Msg.BackToLink, Msg.RouteChanged(Route.Home)).collect { case draw @ Effect.DrawQr(_) => draw }
  }

  def drawsQrOnce: Result = Result.all(
    List(
      drawsAfterBack() ==== List(Effect.DrawQr(sharedUrl)),
      drawsAfterBack(Msg.QrDrawn(sharedUrl, "picture")) ==== Nil,
      drawsAfterBack(Msg.QrTooLong(sharedUrl)) ==== Nil,
    )
  )

  def opensCard: Result = opened.page ==== Page.Card(card, CardMoment.Start)

  def brokenLink: Result = Model.initial(base, site, Route.BrokenCard).page ==== Page.Ask(true)

  def playsCard: Result = Result.all(
    List(
      effects(opened, Msg.RocketTapped) ==== List(Effect.StartCard, Effect.FocusWhenDrawn(Ids.Skip)),
      effects(opened, Msg.SkipCard) ==== List(Effect.SkipToSunrise),
    )
  )

  def followsMoments: Result = {
    val seoul = CardMoment.at(CardTime.Strike)
    Result.all(
      List(
        after(opened, Msg.CardMoved(seoul)).page ==== Page.Card(card, seoul),
        // The picture behind the form sends its first moment too.
        after(home, Msg.CardMoved(seoul)).page ==== home.page,
        CardMoment.at(CardTime.End).stage ==== CardStage.Ended,
      )
    )
  }

  /** Only the first moment of the end moves the focus, so that a visitor can choose another control after it. */
  def focusAtEnd: Result = {
    val sunrise = CardMoment.at(CardTime.Dawn)
    val end     = CardMoment.at(CardTime.End)
    val focus   = List(Effect.FocusWhenFree(Ids.Again))
    Result.all(
      List(
        effects(opened, Msg.CardMoved(CardMoment.at(CardTime.Strike)), Msg.CardMoved(sunrise)) ==== Nil,
        effects(after(opened, Msg.CardMoved(sunrise)), Msg.CardMoved(end)) ==== focus,
        effects(after(opened, Msg.CardMoved(end)), Msg.CardMoved(end)) ==== Nil,
        // The card can end again after Watch again.
        effects(opened, Msg.CardMoved(end), Msg.CardMoved(CardMoment.Start), Msg.CardMoved(end)) ==== focus ++ focus,
        // The picture behind the form has no buttons.
        effects(home, Msg.CardMoved(end)) ==== Nil,
      )
    )
  }

  def watchAgain: Result =
    effects(opened, Msg.WatchAgain) ==== List(Effect.ResetCard, Effect.FocusWhenDrawn(Ids.Rocket))

  def otherCard: Result = {
    val other          = cardFor("Mia")
    val (model, found) =
      Update.all(opened, List(Msg.CardMoved(CardMoment.at(CardTime.End)), Msg.RouteChanged(Route.Card(other))))
    Result.all(
      List(model.page ==== Page.Card(other, CardMoment.Start), Result.assert(found.contains(Effect.ResetCard)))
    )
  }

  def loadingScreen: Result = Result.all(
    List(
      opened.shownPage ==== None,
      after(opened, Msg.PictureMounted).shownPage ==== Some(opened.page),
      after(opened, Msg.PictureFailed).shownPage ==== Some(opened.page),
      effects(opened, Msg.CapabilitiesDetected(Capabilities(webgl = true, canShare = false))) ==== List(
        Effect.MountPicture
      ),
      after(opened, Msg.CapabilitiesDetected(Capabilities(webgl = false, canShare = false))).picture ====
        PictureState.Missing,
    )
  )

  def failsLater: Result = {
    val playing        = after(opened, Msg.PictureMounted, Msg.CardMoved(CardMoment.at(CardTime.Strike)))
    val (model, found) = Update.all(playing, List(Msg.PictureFailed))
    Result.all(
      List(
        model.picture ==== PictureState.Missing,
        model.page ==== Page.Card(card, CardMoment.Start),
        found.headOption ==== Some(Effect.ResetCard),
        pages(found) ==== Nil,
        after(shared, Msg.PictureFailed).page ==== shared.page,
      )
    )
  }

  /** Before the picture is there, only the loading screen shows, so no control of the card can lose the focus. */
  def focusOnLetter: Result = {
    val waiting                                       = after(opened, Msg.PictureMounted)
    def focuses(model: Model, msg: Msg): List[Effect] = effects(model, msg).collect {
      case focus @ (Effect.Focus(_) | Effect.FocusWhenDrawn(_) | Effect.FocusWhenFree(_)) => focus
    }
    val focus                                         = List(Effect.FocusWhenFree(Ids.LetterTitle))
    val stages = CardMoment.Start :: List(1.0, CardTime.Dawn, CardTime.End).map(CardMoment.at)
    Result.all(
      stages.map(moment => focuses(after(waiting, Msg.CardMoved(moment)), Msg.PictureFailed) ==== focus) ++
        List(
          stages.map(_.stage).distinct.length ==== CardStage.values.length,
          focuses(opened, Msg.PictureFailed) ==== Nil,
          focuses(opened, Msg.CapabilitiesDetected(Capabilities(webgl = false, canShare = false))) ==== Nil,
          // The letter is already there.
          focuses(after(waiting, Msg.PictureFailed), Msg.PictureFailed) ==== Nil,
          // The form and the link stay on the page with their controls.
          focuses(after(home, Msg.PictureMounted), Msg.PictureFailed) ==== Nil,
          focuses(after(shared, Msg.PictureMounted), Msg.PictureFailed) ==== Nil,
        )
    )
  }

  def drawsLetter: Result = {
    val drawing                                    = Effect.DrawLetter(CardYear.Year2027)
    val flat                                       = after(opened, Msg.PictureFailed)
    def drawings(model: Model, msgs: Msg*): Result = {
      val (_, found) = Update.all(model, msgs.toList)
      found.filter(_ === drawing) ==== Nil
    }
    val other = Update.all(flat, List(Msg.RouteChanged(Route.Card(cardFor("Olivia")))))
    val again = Update.all(flat, List(Msg.RouteChanged(Route.Home), Msg.RouteChanged(Route.Card(card))))
    Result.all(
      List(
        effects(opened, Msg.PictureFailed).count(_ === drawing) ==== 1,
        effects(opened, Msg.CapabilitiesDetected(Capabilities(webgl = false, canShare = false)))
          .count(_ === drawing) ==== 1,
        other._2.count(_ === drawing) ==== 1,
        again._2.count(_ === drawing) ==== 1,
        drawings(flat, Msg.NoOp, Msg.OpenBuiltWith, Msg.PageViewSent),
        drawings(home, Msg.PictureFailed),
        drawings(opened, Msg.PictureMounted, Msg.CardMoved(CardMoment.at(CardTime.Strike))),
      )
    )
  }

  private val shared: Model = after(home, Msg.FromTyped("Noah"), Msg.ToTyped("Emma"), Msg.MakeCard)

  private def sharedUrl: String = linkOf(shared).fold("")(_.url)

  def backToLink: Result = {
    val looking = after(shared, Msg.VisitCard, Msg.RouteChanged(Route.Card(card)))
    val back    = after(looking, Msg.BackToLink, Msg.RouteChanged(Route.Home))
    Result.all(
      List(
        looking.preview.isDefined ==== true,
        opened.preview ==== None,
        linkOf(back).map(_.url) ==== linkOf(shared).map(_.url),
      )
    )
  }

  def sendYourOwn: Result = {
    val (model, found) = Update.all(opened, List(Msg.SendYourOwn, Msg.RouteChanged(Route.Home)))
    Result.all(
      List(
        model.page ==== Page.Ask(false),
        model.form ==== CardForm.empty(english),
        Result.assert(found.contains(Effect.Go(Route.Home))),
      )
    )
  }

  def copyLink: Result = {
    val (model, found) = Update.all(shared, List(Msg.LinkCopied(LinkCopy.Copied)))
    Result.all(
      List(
        linkOf(model).map(_.copy) ==== Some(LinkCopy.Copied),
        found ==== List(Effect.ResetCopy(CopyNumber(1))),
        linkOf(after(model, Msg.CopyTimeOver(CopyNumber(1)))).map(_.copy) ==== Some(LinkCopy.Ready),
        effects(model, Msg.CopyTimeOver(CopyNumber(1))) ==== Nil,
        effects(shared, Msg.LinkCopied(LinkCopy.Selected)) ==== List(Effect.ResetCopy(CopyNumber(1))),
      )
    )
  }

  def otherLink: Result = linkOf(shared).map(link => (link.url, link.other)) ==== Some(
    (
      base + "#/2027/WyJOb2FoIiwiRW1tYSIsImRlYXIiLCJlbiJd",
      OtherLink(
        base + "card?m=mnGIzbu0uJFwthbZU3bJQLlanIB9SbM3BkCk0ofnpukVcJyqSRI",
        LinkCopy.Ready,
        CopyNumber.NoCopy,
      ),
    )
  )

  private def copiesOf(model: Model): Option[(LinkCopy, LinkCopy)] =
    linkOf(model).map(link => (link.copy, link.other.copy))

  def otherLinkCopy: Result = {
    val (copied, found) = Update.all(shared, List(Msg.OtherLinkCopied(LinkCopy.Copied)))
    Result.all(
      List(
        copiesOf(copied) ==== Some((LinkCopy.Ready, LinkCopy.Copied)),
        found ==== List(Effect.ResetCopy(CopyNumber(1))),
        copiesOf(after(copied, Msg.CopyTimeOver(CopyNumber(1)))) ==== Some((LinkCopy.Ready, LinkCopy.Ready)),
        effects(copied, Msg.CopyTimeOver(CopyNumber(1))) ==== Nil,
        copiesOf(after(shared, Msg.LinkCopied(LinkCopy.Copied))) ==== Some((LinkCopy.Copied, LinkCopy.Ready)),
      )
    )
  }

  /** The page shows the address then, so it must stay until the sender copied it by hand. */
  def otherLinkRefused: Result = {
    val (refused, found) = Update.all(shared, List(Msg.OtherLinkCopied(LinkCopy.Selected)))
    val back             = after(
      refused,
      Msg.VisitCard,
      Msg.RouteChanged(Route.Card(card)),
      Msg.BackToLink,
      Msg.RouteChanged(Route.Home),
    )
    Result.all(
      List(
        copiesOf(refused) ==== Some((LinkCopy.Ready, LinkCopy.Selected)),
        found ==== Nil,
        copiesOf(back) ==== Some((LinkCopy.Ready, LinkCopy.Ready)),
      )
    )
  }

  private val copied: Msg      = Msg.LinkCopied(LinkCopy.Copied)
  private val otherCopied: Msg = Msg.OtherLinkCopied(LinkCopy.Copied)

  private def timeOver(number: Int): Msg = Msg.CopyTimeOver(CopyNumber(number))

  def secondCopy: Result = Result.all(
    List(
      effects(shared, copied, copied) ==== List(Effect.ResetCopy(CopyNumber(1)), Effect.ResetCopy(CopyNumber(2))),
      copiesOf(after(shared, copied, copied, timeOver(1))) ==== Some((LinkCopy.Copied, LinkCopy.Ready)),
      copiesOf(after(shared, copied, copied, timeOver(1), timeOver(2))) ==== Some((LinkCopy.Ready, LinkCopy.Ready)),
      copiesOf(after(shared, otherCopied, otherCopied, timeOver(1))) ==== Some((LinkCopy.Ready, LinkCopy.Copied)),
      copiesOf(after(shared, otherCopied, otherCopied, timeOver(1), timeOver(2))) ====
        Some((LinkCopy.Ready, LinkCopy.Ready)),
    )
  )

  def timersOfBothLinks: Result = {
    val both = after(shared, copied, otherCopied)
    Result.all(
      List(
        copiesOf(after(both, timeOver(1))) ==== Some((LinkCopy.Ready, LinkCopy.Copied)),
        copiesOf(after(both, timeOver(2))) ==== Some((LinkCopy.Copied, LinkCopy.Ready)),
        copiesOf(after(both, timeOver(1), timeOver(2))) ==== Some((LinkCopy.Ready, LinkCopy.Ready)),
      )
    )
  }

  /** The sender changes a name and copies the new link before the timer of the old link is over. */
  def timerOfOldLink: Result = {
    val changed = after(shared, copied, Msg.ChangeNames, Msg.ToTyped("Mia"), Msg.MakeCard)
    val visited = after(
      shared,
      copied,
      Msg.VisitCard,
      Msg.RouteChanged(Route.Card(card)),
      Msg.BackToLink,
      Msg.RouteChanged(Route.Home),
    )
    Result.all(
      List(
        copiesOf(after(changed, copied, timeOver(1))) ==== Some((LinkCopy.Copied, LinkCopy.Ready)),
        copiesOf(after(changed, otherCopied, timeOver(1))) ==== Some((LinkCopy.Ready, LinkCopy.Copied)),
        copiesOf(after(visited, copied, timeOver(1))) ==== Some((LinkCopy.Copied, LinkCopy.Ready)),
        copiesOf(after(visited, copied, timeOver(1), timeOver(2))) ==== Some((LinkCopy.Ready, LinkCopy.Ready)),
      )
    )
  }

  /** The address must stay on the page until the sender copied it by hand. */
  def timerAfterRefusal: Result =
    copiesOf(after(shared, otherCopied, Msg.OtherLinkCopied(LinkCopy.Selected), timeOver(1))) ====
      Some((LinkCopy.Ready, LinkCopy.Selected))

  def onlyLastTimer: Property =
    for {
      copies <- Gen.element1(copied, otherCopied).list(Range.linear(1, 10)).forAll
      other  <- Gen.boolean.forAll
      model    = after(shared, (copies :+ (if (other) otherCopied else copied))*)
      older    = (1 to copies.length).toList.map(timeOver)
      expected = if (other) (LinkCopy.Ready, LinkCopy.Copied) else (LinkCopy.Copied, LinkCopy.Ready)
    } yield Result.all(
      List(
        copiesOf(after(model, older*)) ==== Some(expected),
        copiesOf(after(model, (older :+ timeOver(copies.length + 1))*)) ==== Some((LinkCopy.Ready, LinkCopy.Ready)),
      )
    )

  private def pages(found: List[Effect]): List[TrackedPage] =
    found.collect { case Effect.TrackPageView(_, page) => page }

  def pageViews: Result = Result.all(
    List(
      pages(Update.start(opened)) ==== List(TrackedPage.Card),
      pages(effects(home, Msg.FromTyped("Noah"), Msg.ToTyped("Emma"), Msg.MakeCard)) ==== List(TrackedPage.Link),
      pages(effects(opened, Msg.CardMoved(CardMoment.at(20.0)), Msg.CardMoved(CardMoment.at(39.0)))) ==== Nil,
      // The first address comes through the router too.
      pages(effects(opened, Msg.RouteChanged(Route.Card(card)))) ==== Nil,
    )
  )

  def privatePageViews: Property =
    for {
      name <- Gen.string(Gen.alpha, Range.linear(12, 20)).forAll
      msgs = List(Msg.FromTyped(name), Msg.ToTyped(name), Msg.MakeCard, Msg.VisitCard)
      sent = Route.Card(cardFor(name))
      all  = Update.start(home) ++ effects(home, msgs*) ++ effects(home, Msg.PictureMounted, Msg.RouteChanged(sent))
      text = all.collect {
               case Effect.TrackPageView(address, page) => page.address(address) + page.title
               case Effect.SetTitle(title) => title
             }
    } yield Result.assert(text.nonEmpty && !text.exists(_.contains(name))).log(text.toString)

  private def inKorean(f: SiteLanguage => Result): Result = SiteLanguage.parse("ko").fold(Result.failure)(f)

  def messageFollows: Result = inKorean { korean =>
    val chosen = after(home, Msg.MessageLanguageChosen(korean.language), Msg.SiteLanguageChosen(site))
    Result.all(
      List(
        after(home, Msg.SiteLanguageChosen(korean)).form.language ==== korean.language,
        chosen.form.language ==== korean.language,
        chosen.form.greeting ==== korean.language.defaultGreeting,
      )
    )
  }

  def cardKeepsLanguage: Result = inKorean { korean =>
    after(opened, Msg.SiteLanguageChosen(korean)).messageLanguage ==== english
  }

  private def inLanguages(codes: String*)(f: List[SiteLanguage] => Result): Result =
    codes.toList.traverse(SiteLanguage.parse).fold(Result.failure)(f)

  /** The languages that the page gets, one after the other. */
  private def shown(effects: List[Effect]): List[SiteLanguage] =
    effects.collect { case Effect.ShowSiteLanguage(site) => site }

  private def stored(effects: List[Effect]): List[SiteLanguage] =
    effects.collect { case Effect.StoreSiteLanguage(site) => site }

  private def cardIn(site: SiteLanguage): NewYearCard =
    cardFor("Emma").copy(language = site.language, to = none[Receiver])

  def cardShowsSite: Result = inLanguages("fr") { sites =>
    Result.all(sites.flatMap { french =>
      val route = Route.Card(cardIn(french))
      // The link can come with a new page, or in a tab that shows the form.
      val moved = effects(home, Msg.RouteChanged(route))
      List(
        shown(Update.start(Model.initial(base, site, route))) ==== List(french),
        shown(moved) ==== List(french),
        stored(moved) ==== Nil,
      )
    })
  }

  def senderLanguageComesBack: Result = inLanguages("fr") { sites =>
    Result.all(sites.flatMap { french =>
      val card = cardIn(french)
      val look = List(
        Msg.FromTyped(card.from.value),
        Msg.WithoutNameSet(true),
        Msg.MessageLanguageChosen(french.language),
        Msg.MakeCard,
        Msg.VisitCard,
        Msg.RouteChanged(Route.Card(card)),
      )
      val back = look ++ List(Msg.BackToLink, Msg.RouteChanged(Route.Home))
      List(
        after(home, look*).preview.isDefined ==== true,
        shown(effects(home, look*)) ==== List(french),
        shown(effects(home, back*)) ==== List(french, site),
        after(home, back*).site ==== site,
      )
    })
  }

  private val sendOwn: List[Msg] = List(Msg.SendYourOwn, Msg.RouteChanged(Route.Home))

  def formAfterCard: Result = inLanguages("fr") { sites =>
    Result.all(sites.flatMap { french =>
      val received = Model.initial(base, site, Route.Card(cardIn(french)))
      val form     = after(received, sendOwn*)
      List(
        form.site ==== french,
        form.form.language ==== french.language,
        // The page has this language already, and the visitor did not choose it.
        shown(effects(received, sendOwn*)) ==== Nil,
        stored(effects(received, sendOwn*)) ==== Nil,
      )
    })
  }

  def receiverChoiceStays: Result = inLanguages("fr", "de", "ko") {
    case french :: german :: korean :: Nil =>
      val card   = Msg.RouteChanged(Route.Card(cardIn(french)))
      val chosen = after(home, (card :: sendOwn) ++ List(Msg.SiteLanguageChosen(german))*)
      val again  = after(chosen, card :: sendOwn*)
      Result.all(
        List(
          // The card itself is always in its own language.
          shown(effects(chosen, card)) ==== List(french),
          again.site ==== german,
          again.form.language ==== german.language,
          after(chosen, Msg.RouteChanged(Route.Card(cardIn(korean))) :: sendOwn*).site ==== korean,
        )
      )
    case _ => Result.failure
  }

  def titleGetsName: Result = {
    val named = Texts.tabTitleFor(site.texts, card)
    Result.all(
      List(
        Update.titleOf(opened) ==== site.texts.card.tabTitleForAnyone,
        effects(opened, Msg.PageViewSent) ==== List(Effect.SetTitle(named)),
        effects(opened, Msg.PageViewSent, Msg.PageViewSent) ==== List(Effect.SetTitle(named)),
        Result.assert(named.contains("Emma")),
        SiteLanguage.parse("ko").map(korean => Update.titleOf(after(opened, Msg.SiteLanguageChosen(korean)))) ====
          Some(site.texts.card.tabTitleForAnyone),
      )
    )
  }

  def popUps: Result = Result.all(
    List(
      effects(home, Msg.OpenBuiltWith) ==== List(Effect.ShowDialog(Ids.BuiltWithDialog)),
      effects(home, Msg.OpenBuiltWith, Msg.BuiltWithClosed).lastOption ==== Some(Effect.Focus(Ids.BuiltWithButton)),
      effects(home, Msg.OpenLanguages(LanguageTarget.Message)) ==== List(
        Effect.ShowDialogAt(Ids.LanguagesDialog, Ids.messageLanguage(english))
      ),
      effects(home, Msg.OpenLanguages(LanguageTarget.Message), Msg.LanguagesClosed).lastOption ==== Some(
        Effect.Focus(Ids.MessageLanguage)
      ),
    )
  )

  /** The effects of the last message. */
  private def lastEffects(msgs: Msg*): List[Effect] = {
    val (before, _) = Update.all(home, msgs.toList.dropRight(1))
    val (_, found)  = Update.all(before, msgs.toList.takeRight(1))
    found
  }

  /** The language of the message is the first input, so From comes after it. */
  def afterMessageLanguage: Result = inKorean { korean =>
    val open = Msg.OpenLanguages(LanguageTarget.Message)
    Result.all(
      List(List(Msg.FromTyped("Noah"), Msg.ToTyped("Emma")), Nil).map(typed =>
        lastEffects((typed ++ List(open, Msg.MessageLanguageChosen(korean.language), Msg.LanguagesClosed))*) ====
          List(Effect.FocusWhenDrawn(Ids.From))
      )
    )
  }

  /** The search of the pop-up finds a language of the site by its English name too. */
  def siteLanguagePopUp: Result = inKorean { korean =>
    val open   = Msg.OpenLanguages(LanguageTarget.Site)
    val chosen = List(open, Msg.LanguageSearched("korean"), Msg.MarkedLanguageChosen)
    val model  = after(home, chosen*)
    Result.all(
      List(
        lastEffects(open) ==== List(Effect.ShowDialogAt(Ids.LanguagesDialog, Ids.messageLanguage(english))),
        model.site ==== korean,
        lastEffects(chosen*).contains(Effect.StoreSiteLanguage(korean)) ==== true,
        lastEffects(chosen*).contains(Effect.HideDialog(Ids.LanguagesDialog)) ==== true,
        // With a choice and with Escape, the focus goes back to the button.
        lastEffects((chosen :+ Msg.LanguagesClosed)*) ==== List(Effect.Focus(Ids.SiteLanguage)),
        lastEffects(open, Msg.LanguagesClosed) ==== List(Effect.Focus(Ids.SiteLanguage)),
        // The mark starts at the language of the site, also when the message has another one.
        after(home, Msg.MessageLanguageChosen(korean.language), open)
          .languagePicker
          .flatMap(_.marked) ==== english.some,
        // The language of the message that the sender chose stays.
        after(
          home,
          (Msg.MessageLanguageChosen(korean.language) :: open :: Msg.LanguageSearched("french") ::
            Msg.MarkedLanguageChosen :: Nil)*
        ).form.language ==== korean.language,
      )
    )
  }

  def popUpOnOtherPage: Result = {
    val model =
      after(home, Msg.OpenBuiltWith, Msg.OpenLanguages(LanguageTarget.Message), Msg.RouteChanged(Route.Card(card)))
    (model.builtWithOpen, model.languagePicker.isDefined) ==== ((false, false))
  }
}
