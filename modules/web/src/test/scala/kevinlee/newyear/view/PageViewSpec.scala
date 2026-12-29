package kevinlee.newyear.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.app.*
import kevinlee.newyear.card.{CardTime, CardYear}
import kevinlee.newyear.i18n.{Language, Languages, SiteLanguage}
import kevinlee.newyear.model.{NewYearCard, PersonName, Receiver, Route}
import kevinlee.newyear.util.{CardPlayer, EnterKey, LinkCopier}
import tyrian.Tag

/** Tests of the HTML of the pages. */
object PageViewSpec extends Properties {

  override def tests: List[Test] = List(
    example("the form has the inputs From and To, and the greetings only with a name in To", inputs),
    example("the form has its own address with no names, also after a link that nobody can read", formAddress),
    example("Enter goes from From to To and then to the language", enterOrder),
    example("To is off while the checkbox for a card with no name is selected", withoutName),
    example("the form shows what is missing", missing),
    example("a broken link shows a notice", notice),
    example("the page with the link has the link, the QR code and the way to the card", share),
    example("while the browser draws the QR code, the page has an empty box for it", drawingQr),
    example("a link that is too long for a QR code has a text about it, and no box and no Save button", tooLongForQr),
    example("the link for LinkedIn and Discord is small text at the end, with a note about the names", otherLink),
    example("a refused copy of the other link shows its address", otherLinkRefused),
    example("a screen reader hears the result of the copy of each link", copyStatus),
    example("the rocket has the button that starts the sound", rocket),
    example("the buttons follow the stages of the card", stages),
    example("Watch again has the id that gets the focus", watchAgain),
    example("the place name stays in the language of the card", placeLanguage),
    example("a screen reader gets the message at the end, and not before", message),
    example("a browser that cannot draw shows the message as a text", letter),
    example("a screen reader gets the heading of the letter in the language of its button", letterHeading),
    example("the heading of the letter can get the focus, and Tab does not stop there", letterFocus),
    example("nobody sees the marks for the lines", noMarks),
    example("the page has only one canvas, and it has a description", picture),
    example("when the drawing fails, the form, the badge and the pop-ups keep their places on the page", places),
    example("with no picture, its place is empty and nobody sees it", emptyPicture),
  )

  private def ready(route: Route): Model =
    Model.initial("https://new-year.kevinly.dev/", Languages.English, route).copy(picture = PictureState.Ready)

  private val card: NewYearCard = NewYearCard(
    PersonName.unsafeFrom("Noah"),
    Receiver(PersonName.unsafeFrom("Emma"), Languages.English.language.defaultGreeting).some,
    Languages.English.language,
    CardYear.Year2027,
  )

  private val home: Model   = ready(Route.Home)
  private val opened: Model = ready(Route.Card(card))

  private def html(model: Model, msgs: Msg*): String = {
    val (last, _) = Update.all(model, msgs.toList)
    PageView.view(last).toString
  }

  private def attributes(name: String, msgs: Msg*): List[Option[String]] =
    "<input[^>]*>".r.findAllIn(html(home, msgs*)).toList.map(attributeOf(name))

  private def attributeOf(name: String)(element: String): Option[String] =
    (" " + name + "=\"([^\"]*)\"").r.findFirstMatchIn(element).map(_.group(1))

  private def has(page: String, part: String): Result = Result.assert(page.contains(part)).log(page + " has no " + part)
  private def hasNot(page: String, part: String): Result =
    Result.assert(!page.contains(part)).log(page + " has " + part)

  def inputs: Result = Result.all(
    List(
      attributes("id") ==== List(Ids.From.some, Ids.To.some, Ids.WithoutName.some),
      attributes("type", Msg.ToTyped("Emma")) ====
        List("text".some, "text".some, "checkbox".some, "radio".some, "radio".some),
    )
  )

  /** With no `action`, the address of the form is the address of the page, and the Google tag can send it. */
  def formAddress: Result = Result.all(
    List(html(home), html(ready(Route.BrokenCard))).map(page =>
      "<form[^>]*>".r.findAllIn(page).toList.map(attributeOf("action")) ==== List("./".some)
    )
  )

  def enterOrder: Result =
    attributes(EnterKey.NextId, Msg.FromTyped("Noah"), Msg.ToTyped("Emma")).take(2) ====
      List(Ids.To.some, Ids.MessageLanguage.some)

  def withoutName: Result = {
    val disabled =
      "<input[^>]*>".r.findAllIn(html(home, Msg.WithoutNameSet(true))).toList.filter(_.contains(" disabled"))
    disabled.flatMap(attributeOf("id")) ==== List(Ids.To)
  }

  def missing: Result = {
    val texts = Languages.English.texts.form
    val page  = html(home, Msg.MakeCard)
    Result.all(List(has(page, texts.fromMissing), has(page, texts.toMissing), hasNot(html(home), texts.fromMissing)))
  }

  def notice: Result = {
    val text = Languages.English.texts.form.brokenLink
    Result.all(List(has(html(ready(Route.BrokenCard)), text), hasNot(html(home), text)))
  }

  def share: Result = {
    val texts = Languages.English.texts.link
    val msgs  = List(Msg.FromTyped("Noah"), Msg.ToTyped("Emma"), Msg.MakeCard)
    val url   = "https://new-year.kevinly.dev/" + Route.render(Route.Card(card))
    val page  = html(home, (msgs :+ Msg.QrDrawn(url, "data:picture"))*)
    Result.all(
      List(url, "data:picture", texts.visit, texts.copy, texts.changeNames, "The card for Emma").map(has(page, _))
    )
  }

  private def sharePage(site: SiteLanguage, msgs: Msg*): String = html(
    home.copy(site = site),
    (List(Msg.FromTyped("Noah"), Msg.ToTyped("Emma"), Msg.MakeCard) ++ msgs)*
  )

  /** The box for the QR code, before the picture is there. */
  private val emptyBox: String = """<div class="qr"></div>"""

  def drawingQr: Result = {
    val texts = Languages.English.texts.link
    val page  = sharePage(Languages.English)
    Result.all(
      List(has(page, emptyBox), has(page, ">" + texts.lead + "<"), has(page, ">" + texts.saveQrCode + "<"))
    )
  }

  def tooLongForQr: Result = SiteLanguage.parse("ko").fold(Result.failure) { korean =>
    val tooLong = Msg.QrTooLong("https://new-year.kevinly.dev/" + Route.render(Route.Card(card)))
    val sharing = Msg.CapabilitiesDetected(Capabilities(webgl = true, canShare = true))
    Result.all(List(Languages.English, korean).flatMap { site =>
      val texts = site.texts.link
      val page  = sharePage(site, tooLong)
      List(
        has(page, ">" + texts.leadWithoutQrCode + "<"),
        hasNot(page, ">" + texts.lead + "<"),
        hasNot(page, "class=\"qr\""),
        hasNot(page, ">" + texts.saveQrCode + "<"),
        // With no Share button too, there is no empty row.
        hasNot(page, "class=\"row\""),
        has(sharePage(site, sharing, tooLong), ">" + texts.share + "<"),
        // The link still works.
        has(page, ">" + texts.copy + "<"),
        has(page, ">" + texts.visit + "<"),
      )
    })
  }

  private def otherInput(page: String): Option[String] =
    "<input[^>]*>".r.findAllIn(page).toList.find(input => attributeOf("id")(input).contains_(Ids.OtherUrl))

  def otherLink: Result = SiteLanguage.parse("ko").fold(Result.failure) { korean =>
    Result.all(List(Languages.English, korean).flatMap { site =>
      val texts = site.texts.link
      val page  = sharePage(site)
      val input = otherInput(page)
      List(
        input.flatMap(attributeOf("value")) ====
          Some("https://new-year.kevinly.dev/card?m=mnGIzbu0uJFwthbZU3bJQLlanIB9SbM3BkCk0ofnpukVcJyqSRI"),
        // Nobody sees the address, and Tab does not stop at it.
        input.flatMap(attributeOf("class")) ==== Some("sr"),
        input.flatMap(attributeOf("tabindex")) ==== Some("-1"),
        has(page, s"""${LinkCopier.InputId}="${Ids.OtherUrl}""""),
        has(page, s"""aria-describedby="${Ids.OtherTitle} ${Ids.OtherNote}""""),
        has(page, s"""class="other-title">${texts.previewOnly}</p>"""),
        // The note is the end of the page with the link.
        has(page, s"""<p id="${Ids.OtherNote}">${texts.previewNote}</p></div></section>"""),
        // The normal link is the first one that a person sees.
        Result.assert(page.indexOf(Ids.ShareUrl) < page.indexOf(Ids.OtherUrl)).log(page),
      )
    })
  }

  def otherLinkRefused: Result = {
    val page = sharePage(Languages.English, Msg.OtherLinkCopied(LinkCopy.Selected))
    Result.all(
      List(
        otherInput(page).flatMap(attributeOf("class")) ==== Some("other-url"),
        has(page, ">" + Languages.English.texts.link.selected + "<"),
        has(page, ">" + Languages.English.texts.link.copy + "<"),
      )
    )
  }

  /** The texts for a screen reader about the copy: first for the normal link, then for the other link. */
  private def statuses(page: String): List[String] =
    """<div[^>]* role="status"[^>]*>([^<]*)</div>""".r.findAllMatchIn(page).toList.map(_.group(1))

  /** The 2 areas are there from the start, because a screen reader tells only the changes of an area. */
  def copyStatus: Result = SiteLanguage.parse("ko").fold(Result.failure) { korean =>
    Result.all(List(Languages.English, korean).flatMap { site =>
      val texts = site.texts.link
      List(
        statuses(sharePage(site)) ==== List("", ""),
        statuses(sharePage(site, Msg.LinkCopied(LinkCopy.Copied))) ==== List(texts.copiedStatus, ""),
        statuses(sharePage(site, Msg.LinkCopied(LinkCopy.Selected))) ==== List(texts.selectedStatus, ""),
        statuses(sharePage(site, Msg.OtherLinkCopied(LinkCopy.Copied))) ==== List("", texts.copiedStatus),
        statuses(sharePage(site, Msg.OtherLinkCopied(LinkCopy.Selected))) ==== List("", texts.selectedStatus),
        statuses(sharePage(site, Msg.LinkCopied(LinkCopy.Copied), Msg.CopyTimeOver(CopyNumber(1)))) ==== List("", ""),
      )
    })
  }

  def rocket: Result = {
    val page = html(opened)
    Result.all(
      List(has(page, s"id=\"${Ids.Rocket}\""), has(page, CardPlayer.StartAttribute), has(page, "Tap the rocket"))
    )
  }

  private def at(t: Double): String = html(opened, Msg.CardMoved(CardMoment.at(t)))

  def stages: Result = {
    val texts                                               = Languages.English.texts.card
    def shows(page: String, expected: List[String]): Result =
      List(texts.tap, texts.skip, texts.again, texts.sendYourOwn).filter(text => page.contains(">" + text + "<")) ====
        expected
    Result.all(
      List(
        shows(html(opened), List(texts.tap)),
        shows(at(1.0), List(texts.skip)),
        shows(at(CardTime.Dawn), Nil),
        shows(at(CardTime.End), List(texts.again, texts.sendYourOwn)),
      )
    )
  }

  def watchAgain: Result = {
    val again = s"""<button id="${Ids.Again}" type="button">${Languages.English.texts.card.again}</button>"""
    Result.all(List(has(at(CardTime.End), again), hasNot(at(CardTime.Dawn), again)))
  }

  /** The words of the card and its buttons are in the language of the card, not in the one of the site. */
  def placeLanguage: Result = SiteLanguage.parse("ko").fold(Result.failure) { korean =>
    val greeting                = korean.language.defaultGreeting
    val koreanCard              = card.copy(language = korean.language, to = card.to.map(_.copy(greeting = greeting)))
    def page(t: Double): String = html(ready(Route.Card(koreanCard)), Msg.CardMoved(CardMoment.at(t)))
    val seoul = html(opened, Msg.SiteLanguageChosen(korean), Msg.CardMoved(CardMoment.at(CardTime.Strike)))
    Result.all(
      List(
        has(seoul, "Seoul, South Korea"),
        has(seoul, "00:00"),
        has(seoul, Languages.English.texts.card.skip),
        has(html(ready(Route.Card(koreanCard))), korean.texts.card.tap),
        has(page(1.0), korean.texts.card.skip),
        has(page(CardTime.End), korean.texts.card.again),
        has(page(CardTime.End), korean.texts.card.sendYourOwn),
      )
    )
  }

  def message: Result = Result.all(
    List(
      hasNot(at(20.0), "Dear Emma,"),
      has(at(CardTime.End), "Dear Emma,"),
      has(at(CardTime.End), "Happy New Year!"),
    )
  )

  def letter: Result = {
    val page = html(opened.copy(picture = PictureState.Missing))
    Result.all(
      List(
        has(page, "2027, Year of the Red Sheep"),
        has(page, "Dear Emma,"),
        has(page, "From Noah"),
        has(page, "Send your own"),
        "<canvas[^>]*>".r.findAllIn(page).toList.flatMap(attributeOf("id")) ==== List(Ids.LetterPicture),
      )
    )
  }

  /** The language of `main` and the text of the hidden heading in it. */
  private def headingOf(page: String): List[(String, String)] =
    """<main[^>]* lang="([^"]*)"[^>]*><h1[^>]* class="sr"[^>]*>([^<]*)</h1>"""
      .r
      .findAllMatchIn(page)
      .map(found => (found.group(1), found.group(2)))
      .toList

  /** The page with the animation has the same heading and the same language. */
  def letterHeading: Result = Language.parse("ko").fold(Result.failure) { korean =>
    // The site has no texts in this language, so the heading and the button are in the language of the site.
    val messageOnly = korean.copy(code = "ja")

    def check(shown: NewYearCard, lang: String, heading: String): List[Result] = {
      val model = ready(Route.Card(shown))
      val page  = html(model.copy(picture = PictureState.Missing))
      List(
        headingOf(page) ==== List((lang, heading)),
        headingOf(html(model)) ==== List((lang, heading)),
        "<h1".r.findAllIn(page).length ==== 1,
        "<p class=\"letter-wish\"[^>]*>".r.findAllIn(page).toList.flatMap(attributeOf("lang")).distinct ====
          List(shown.language.code),
      )
    }

    Result.all(
      check(card, "en", "Emma, a New Year card is here for you") ++
        check(card.copy(to = none), "en", "A New Year card is here for you") ++
        check(card.copy(language = korean), "ko", "Emma, 새해 카드가 도착했어요") ++
        check(card.copy(language = korean, to = none), "ko", "새해 카드가 도착했어요") ++
        check(card.copy(language = messageOnly), "en", "Emma, a New Year card is here for you")
    )
  }

  def letterFocus: Result = {
    val headings = "<h1[^>]*>".r.findAllIn(html(opened.copy(picture = PictureState.Missing))).toList
    Result.all(
      List(
        headings.map(attributeOf("id")) ==== List(Some(Ids.LetterTitle)),
        headings.map(attributeOf("tabindex")) ==== List(Some("-1")),
      )
    )
  }

  def noMarks: Result = Result.all(
    Languages.all.map { language =>
      val other: NewYearCard = card.copy(language = language, to = none)
      hasNot(html(ready(Route.Card(other)).copy(picture = PictureState.Missing)), "|")
    } :+ Result.assert(Language.parse("ko").isDefined)
  )

  def picture: Result = {
    val canvases = "<canvas[^>]*>".r.findAllIn(html(home)).toList
    Result.all(
      List(
        canvases.flatMap(attributeOf("role")) ==== List("img"),
        canvases.flatMap(attributeOf("aria-label")) ==== List(Languages.English.texts.card.picture),
        canvases.length ==== 1,
      )
    )
  }

  /** The elements directly in the element of the application: the name and the key of each one. */
  private def placesOf(model: Model): List[(String, Option[String])] = PageView.view(model) match {
    case Tag(_, _, children, _) => children.collect { case Tag(name, _, _, key) => (name, key) }
    case _ => Nil
  }

  /** When one of these elements changes, the browser takes the elements after it out of the page and puts them back. Then
    * they lose the focus, and a `<dialog>` is no longer modal.
    */
  def places: Result = {
    val link                                        = List(Msg.FromTyped("Noah"), Msg.ToTyped("Emma"), Msg.MakeCard)
    val ended                                       = Msg.CardMoved(CardMoment.at(CardTime.End))
    val pages                                       = List(
      (home, List(Msg.FromTyped("Noah")), 0),
      (home, List(Msg.OpenLanguages), 1),
      (home, List(Msg.OpenBuiltWith), 1),
      (home, link, 0),
      (home, link :+ Msg.OpenBuiltWith, 1),
      (opened, Nil, 0),
      (opened, List(Msg.OpenBuiltWith), 1),
      (opened, List(ended, Msg.OpenBuiltWith), 1),
    )
    def after(model: Model, msgs: List[Msg]): Model = {
      val (last, _) = Update.all(model, msgs)
      last
    }
    Result.all(pages.flatMap {
      case (model, msgs, popUps) =>
        val before = placesOf(after(model, msgs))
        List(
          placesOf(after(model, msgs :+ Msg.PictureFailed)) ==== before,
          // An element with no key can get the place of another one.
          Result.assert(before.forall { case (_, key) => key.isDefined }).log(before.toString),
          before.count { case (name, _) => name === "dialog" } ==== popUps,
        )
    })
  }

  def emptyPicture: Result = {
    val empty = """<div hidden=""></div>"""
    Result.all(
      List(home, opened).flatMap(model =>
        List(has(html(model.copy(picture = PictureState.Missing)), empty), hasNot(html(model), empty))
      )
    )
  }
}
