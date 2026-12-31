package kevinlee.newyear.view

import cats.syntax.all.*
import kevinlee.newyear.app.*
import kevinlee.newyear.card.{CardPlace, CardStage}
import kevinlee.newyear.i18n.{Language, Languages, SiteLanguage, SiteTexts}
import kevinlee.newyear.message.{LineRole, MessageFont, MessageLayout}
import kevinlee.newyear.model.{NewYearCard, PersonName, TextDirection}
import kevinlee.newyear.util.{CardPlayer, EnterKey, LinkCopier}
import org.scalajs.dom
import tyrian.{Elem, Html}
import tyrian.Html.*

/** The pages of the site over the picture: the form, the link to share, and the card. */
object PageView {

  def view(model: Model): Html[Msg] = {
    val flat  = model.picture === PictureState.Missing
    val texts = model.site.texts
    // Each element has a key, and the picture and the page keep their places when the drawing fails. When an element at the
    // start goes away or gets another key, the browser takes the elements after it out of the page and puts them back. Then
    // an input loses the focus, and an open pop-up is no longer modal.
    div(cls := (if (flat) "app flat" else "app"))(
      (if (flat) div(attribute("hidden", ""))()
       else
         div(cls := "stage")(
           tag("canvas")(
             id := Ids.Picture,
             attribute("role", "img"),
             leftToRight,
             attribute("aria-label", texts.card.picture),
           )()
         )).setKey("stage"),
      div(
        model.shownPage.fold[Elem[Msg]](tyrian.Empty) {
          case Page.Ask(broken) => div(siteLanguages(model.site), ask(model.site, model.form, broken)).setKey("ask")
          case Page.Share(link) =>
            div(siteLanguages(model.site), share(texts, link, model.capabilities.exists(_.canShare))).setKey("share")
          case Page.Card(card, _) if flat => letter(model, card).setKey("letter")
          case Page.Card(card, moment) => cardPage(model, card, moment).setKey("card")
        }
      ).setKey("page"),
      BuiltWithView.opener(model).getOrElse(tyrian.Empty),
      BuiltWithView.popUp(model).getOrElse(tyrian.Empty),
      LanguagesView.popUp(model).getOrElse(tyrian.Empty),
    )
  }

  /** The page has the direction of the language of the site. A link has no language, and the picture gives its direction to the
    * texts in it, so both always go from left to right.
    */
  private val leftToRight: tyrian.Attr[Msg] = attribute("dir", TextDirection.LeftToRight.code)

  // --- the languages ---------------------------------------------------------------------------------

  /** The switch for the language of the site. Each language has its own name. */
  private def siteLanguages(site: SiteLanguage): Html[Msg] =
    div(cls := "languages")(
      select(
        id := Ids.SiteLanguage,
        attribute("aria-label", site.texts.page.language),
        onChange(code => SiteLanguage.parse(code).fold(Msg.NoOp)(Msg.SiteLanguageChosen.apply)),
      )(
        Languages
          .sites
          .map(_.language)
          .map(language =>
            option(
              value := language.code,
              attribute("lang", language.code),
              selected(language === site.language),
            )(text(language.nativeName))
          )
      )
    )

  // --- the form --------------------------------------------------------------------------------------

  /** What to type in From: only the name, or the whole signature when the card adds no words to it. */
  private def fromHint(site: SiteLanguage, message: Language): String = {
    val texts = site.texts.form
    if (!message.showsSenderAsTyped) texts.fromHint
    else if (message === site.language) texts.fromHintExample.getOrElse(texts.fromHintAsTyped)
    else texts.fromHintAsTyped
  }

  private def ask(site: SiteLanguage, form: CardForm, broken: Boolean): Html[Msg] = {
    val texts  = site.texts.form
    val notice =
      if (broken)
        p(cls := "notice", attribute("role", "alert"))(
          text(texts.brokenLink)
        )
      else tyrian.Empty
    tag("form")(
      cls := "card",
      // The browser never opens this address. With no `action`, the address of the form is the address of the page. After
      // a link that nobody can read, that address still has the names, and the Google tag sends the address of a form.
      attribute("action", "./"),
      attribute("novalidate", ""),
      attribute("autocomplete", "off"),
      onEvent("submit", (_: dom.Event) => Msg.MakeCard).usePreventDefault,
    )(
      notice,
      h1(text(texts.title)),
      p(cls := "lead")(text(texts.lead)),
      field(
        Ids.From,
        texts.from,
        fromHint(site, form.language),
        form.from,
        Option.when(form.checked && form.sender.isEmpty)(texts.fromMissing),
        // To is off when the card has no name, and then it cannot get the focus.
        List(attribute(EnterKey.NextId, if (form.withoutName) Ids.WithoutName else Ids.To)),
        Msg.FromTyped.apply,
      )(),
      field(
        Ids.To,
        texts.to,
        texts.toHint,
        if (form.withoutName) "" else form.to,
        Option.when(form.checked && form.receiverMissing)(texts.toMissing),
        List(
          attribute(EnterKey.NextId, Ids.MessageLanguage),
          attribute(EnterKey.NextIdWhenEmpty, Ids.WithoutName),
          disabled(form.withoutName),
        ),
        Msg.ToTyped.apply,
      )(withoutName(texts, form.withoutName)),
      LanguagesView.opener(texts, form.language),
      greetings(texts, form),
      button(id := Ids.MakeCard, cls := "main", attribute("type", "submit"))(text(texts.submit)),
    )
  }

  /** The sender selects it to send a card with no name, so that nobody skips To by mistake. */
  private def withoutName(texts: SiteTexts.Form, selected: Boolean): Html[Msg] =
    label(cls := "without-name")(
      input(
        id := Ids.WithoutName,
        attribute("type", "checkbox"),
        attribute(EnterKey.NextId, Ids.MessageLanguage),
        checked(selected),
        onEvent("change", (event: dom.Event) => withoutNameIn(event)),
      ),
      span(text(texts.withoutName)),
    )

  private def withoutNameIn(event: dom.Event): Msg = event.target match {
    case box: dom.HTMLInputElement => Msg.WithoutNameSet(box.checked)
    case _ => Msg.NoOp
  }

  /** A name. `more` are the attributes of this input, for example where Enter goes, see [[EnterKey]]. `below` is between
    * the input and its error.
    */
  private def field(
    fieldId: String,
    name: String,
    hint: String,
    content: String,
    error: Option[String],
    more: List[tyrian.Attr[Msg]],
    msg: String => Msg,
  )(below: Html[Msg]*): Html[Msg] = {
    val errorId    = fieldId + "-error"
    val attributes = List[tyrian.Attr[Msg]](
      id := fieldId,
      attribute("type", "text"),
      attribute("placeholder", hint),
      attribute("aria-describedby", errorId),
      attribute("aria-invalid", error.isDefined.toString),
      // The label of the Enter key on the keyboard of a phone.
      attribute("enterkeyhint", "next"),
      value := content,
      onInput(msg),
    )
    div(cls := "field")(
      List(label(attribute("for", fieldId))(text(name)), input(attributes ++ more)) ++ below.toList ++
        List(span(id := errorId, cls := "error", attribute("role", "alert"))(text(error.getOrElse(""))))
    )
  }

  private def writtenWith(language: Language, font: MessageFont): List[tyrian.Attr[Msg]] =
    List(
      attribute("lang", language.code),
      attribute("dir", language.direction.code),
      styles("font-family" -> font.stack),
    )

  /** The language, the direction and the font of a text of a message. */
  private def written(language: Language, names: List[PersonName]): List[tyrian.Attr[Msg]] =
    writtenWith(language, MessageFont.of(language, names))

  /** [[written]] for a text of a card that has no name, for example a button. */
  private def writtenIn(language: Language): List[tyrian.Attr[Msg]] = writtenWith(language, MessageFont.of(language))

  /** A text of the message in its pieces, see `Language.piecesOf`. The styles keep each piece on 1 line when it fits. A browser
    * shows no space at the end of a box, so the space at the end of a piece is after its box.
    */
  private def textOf(pieces: List[String]): List[Elem[Msg]] = pieces match {
    case whole :: Nil => List(text(whole))
    case _ =>
      pieces
        .flatMap(piece => span(cls := "piece")(text(piece.trim)) :: Option.when(piece.endsWith(" "))(text(" ")).toList)
  }

  /** The ways to start the message in its language, each with the real name. With no name there is no choice. */
  private def greetings(texts: SiteTexts.Form, form: CardForm): Html[Msg] = {
    val attributes = written(form.language, form.sender.toList ++ form.receiver.toList)
    val choices    = form
      .receiver
      .fold(List(p(attributes)(textOf(form.language.piecesOf(form.language.message.newYearTall)))))(name =>
        form.language.message.greetings.toList.map { greeting =>
          val radio = List[tyrian.Attr[Msg]](
            id := Ids.greeting(greeting),
            attribute("type", "radio"),
            attribute("name", "greeting"),
            // The sender sees the whole form before the button submits it.
            attribute(EnterKey.NextId, Ids.MakeCard),
            value := greeting.id,
            checked(form.greeting === greeting),
            onChange(_ => Msg.GreetingChosen(greeting)),
          )
          label(input(radio), span(attributes)(text(greeting.text.fill(name.value))))
        }
      )
    fieldset(cls := "greet")(legend(text(texts.greeting)) :: choices)
  }

  // --- the link ---------------------------------------------------------------------------------------

  private def copyText(texts: SiteTexts.Link, copy: LinkCopy): String = copy match {
    case LinkCopy.Ready => texts.copy
    case LinkCopy.Copied => texts.copied
    case LinkCopy.Selected => texts.selected
  }

  /** The result of a copy for a screen reader. It is on the page from the start, because a screen reader tells only the
    * changes of a status.
    */
  private def copyStatus(texts: SiteTexts.Link, copy: LinkCopy): Html[Msg] =
    div(cls := "sr", attribute("role", "status"))(
      text(copy match {
        case LinkCopy.Ready => ""
        case LinkCopy.Copied => texts.copiedStatus
        case LinkCopy.Selected => texts.selectedStatus
      })
    )

  /** The button that copies the other link, with the apps that it is for and its note. It is small text at the end of the
    * page, so that nobody takes it for the button that copies the normal link. The address shows only when the browser
    * refused to copy it.
    */
  private def otherLink(texts: SiteTexts.Link, other: OtherLink): Html[Msg] =
    div(cls := "other-link")(
      input(
        id := Ids.OtherUrl,
        leftToRight,
        cls := (other.copy match {
          case LinkCopy.Selected => "other-url"
          case LinkCopy.Ready | LinkCopy.Copied => "sr"
        }),
        attribute("type", "text"),
        attribute("readonly", ""),
        attribute("tabindex", "-1"),
        attribute("aria-label", texts.previewOnly),
        value := other.url,
      ),
      p(id := Ids.OtherTitle, cls := "other-title")(text(texts.previewOnly)),
      button(
        attribute("type", "button"),
        attribute(LinkCopier.InputId, Ids.OtherUrl),
        attribute("aria-describedby", Ids.OtherTitle + " " + Ids.OtherNote),
      )(text(copyText(texts, other.copy))),
      copyStatus(texts, other.copy),
      p(id := Ids.OtherNote)(text(texts.previewNote)),
    )

  private def share(site: SiteTexts, link: SharedLink, canShare: Boolean): Html[Msg] = {
    val texts   = site.link
    // A link that is too long for a QR code has no box and no button for it.
    val tooLong = link.qr === QrPicture.TooLong
    val qrCode  = link.qr match {
      case QrPicture.Drawing => div(cls := "qr")().some
      case QrPicture.Ready(picture) => img(cls := "qr", src := picture, attribute("alt", texts.qrCode)).some
      case QrPicture.TooLong => none[Html[Msg]]
    }
    val save    =
      Option.unless(tooLong)(button(attribute("type", "button"), onClick(Msg.SaveQr))(text(texts.saveQrCode)))
    val send    =
      Option.when(canShare)(button(attribute("type", "button"), onClick(Msg.ShareLink))(text(texts.share)))
    val row     = (save.toList ++ send.toList).toNel.map(buttons => div(cls := "row")(buttons.toList))
    section(cls := "card", attribute("aria-labelledby", Ids.ShareTitle))(
      List[Html[Msg]](
        h1(id := Ids.ShareTitle, attribute("tabindex", "-1"))(text(Texts.readyFor(site, link.card))),
        p(cls := "lead")(text(if (tooLong) texts.leadWithoutQrCode else texts.lead)),
      ) ++ qrCode.toList ++ List[Html[Msg]](
        div(cls := "link")(
          input(
            id := Ids.ShareUrl,
            leftToRight,
            attribute("type", "text"),
            attribute("readonly", ""),
            attribute("aria-label", texts.address),
            value := link.url,
          ),
          // `LinkCopier` copies the link during the click.
          button(attribute("type", "button"), attribute(LinkCopier.InputId, Ids.ShareUrl))(
            text(copyText(texts, link.copy))
          ),
        ),
        copyStatus(texts, link.copy),
      ) ++ row.toList ++ List[Html[Msg]](
        button(cls := "main", attribute("type", "button"), onClick(Msg.VisitCard))(text(texts.visit)),
        button(cls := "plain", attribute("type", "button"), onClick(Msg.ChangeNames))(text(texts.changeNames)),
        otherLink(texts, link.other),
      )
    )
  }

  // --- the card ----------------------------------------------------------------------------------------

  /** A button on a card, in the language of the card. The site can have no texts in this language. */
  private def cardButton(card: NewYearCard, attributes: tyrian.Attr[Msg]*)(content: Elem[Msg]): Html[Msg] =
    button((attribute("type", "button") :: attributes.toList) ++ writtenIn(card.language))(content)

  /** The button that brings the sender back to the link, in the language of the titles of the card. */
  private def backToLink(site: SiteLanguage, classes: String): Html[Msg] =
    button(
      List[tyrian.Attr[Msg]](cls := classes, attribute("type", "button"), onClick(Msg.BackToLink)) ++
        writtenWith(site.language, MessageFont.of(site))
    )(text(site.texts.card.backToLink))

  /** The way back to the link for the sender, and to the form for everybody else. */
  private def nextStep(model: Model, card: NewYearCard): Html[Msg] =
    if (model.preview.isDefined) backToLink(model.siteOf(card), "own")
    else cardButton(card, cls := "own", onClick(Msg.SendYourOwn))(text(card.language.buttons.sendYourOwn))

  /** The name of the place and its clock, in the language of the card. */
  private def placeLabel(card: NewYearCard, moment: CardMoment): Html[Msg] = {
    val places = card.language.places
    val words  = moment.label.toList.flatMap { label =>
      val name = label.place match {
        case CardPlace.Sydney => places.sydney
        case CardPlace.Seoul => places.seoul
        case CardPlace.London => places.london
      }
      List[Elem[Msg]](span(cls := "place-name")(text(name)), span(cls := "place-clock")(text(label.clock)))
    }
    div((cls := (if (words.isEmpty) "place away" else "place")) :: writtenIn(card.language))(words)
  }

  private def cardPage(model: Model, card: NewYearCard, moment: CardMoment): Html[Msg] = {
    val site                      = model.siteOf(card)
    val buttons                   = card.language.buttons
    val controls: List[Elem[Msg]] = moment.stage match {
      case CardStage.Waiting =>
        List(
          cardButton(
            card,
            id := Ids.Rocket,
            cls := "rocket",
            attribute(CardPlayer.StartAttribute, ""),
            onClick(Msg.RocketTapped),
          )(span(text(buttons.tap))).setKey("rocket")
        ) ++ Option
          .when(model.preview.isDefined)(backToLink(site, "corner").setKey("back"))
          .toList
      case CardStage.Journey =>
        List(
          cardButton(card, id := Ids.Skip, cls := "corner", onClick(Msg.SkipCard))(text(buttons.skip)).setKey("skip")
        )
      case CardStage.Sunrise => Nil
      case CardStage.Ended =>
        List(
          div(cls := "end")(
            cardButton(card, id := Ids.Again, onClick(Msg.WatchAgain))(text(buttons.again)),
            nextStep(model, card),
          ).setKey("end")
        )
    }
    // The letters are a picture, so a screen reader gets the message from here.
    val message                   =
      if (moment.stage === CardStage.Ended)
        MessageLayout.textOf(card).map(line => p(attribute("lang", card.language.code))(text(line)))
      else Nil
    tag("main")(cls := "card-page", attribute("lang", site.language.code))(
      List[Elem[Msg]](
        h1(cls := "sr")(text(Texts.headingFor(site.texts, card))),
        placeLabel(card, moment),
        div(cls := "sr", attribute("aria-live", "polite"))(message),
      ) ++ controls
    )
  }

  private def letterClass(role: LineRole): String = role match {
    case LineRole.Greeting => "letter-greeting"
    case LineRole.NewYear => "letter-new-year"
    case LineRole.Wish => "letter-wish"
    case LineRole.Signature => "letter-signature"
  }

  /** The card in a browser that cannot draw the animation. The words are texts and not a part of the picture, so they show
    * also when the browser cannot draw the picture.
    */
  private def letter(model: Model, card: NewYearCard): Html[Msg] = {
    val site       = model.siteOf(card)
    val attributes = written(card.language, card.from :: card.to.toList.map(_.name))
    val year       = p((cls := "letter-year") :: attributes)(text(card.language.calendar.titleOf(card.year)))
    val message    = MessageLayout.partsOf(card).map {
      case (role, pieces) => p((cls := letterClass(role)) :: attributes)(textOf(pieces))
    }
    tag("main")(cls := "letter", attribute("lang", site.language.code))(
      h1(id := Ids.LetterTitle, cls := "sr", attribute("tabindex", "-1"))(text(Texts.headingFor(site.texts, card))),
      div(cls := "letter-paper")(
        div(cls := "letter-window", attribute("aria-hidden", "true"))(tag("canvas")(id := Ids.LetterPicture)()),
        div(cls := "letter-words")((year :: message) :+ nextStep(model, card)),
      )
    )
  }
}
