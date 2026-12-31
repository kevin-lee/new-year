package kevinlee.newyear.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.app.*
import kevinlee.newyear.card.{CardTime, CardYear}
import kevinlee.newyear.i18n.{ButtonsTexts, Language, Languages, PlacesTexts, SiteLanguage}
import kevinlee.newyear.model.{NewYearCard, PersonName, Receiver, Route}
import kevinlee.newyear.util.{CardPlayer, EnterKey, LinkCopier}
import tyrian.Tag

/** Tests of the HTML of the pages. */
object PageViewSpec extends Properties {

  override def tests: List[Test] = List(
    example("the form has the inputs From and To, and the greetings only with a name in To", inputs),
    example(
      "the hint of From tells when the card shows the name as typed, with an example in the language of the site",
      fromHint
    ),
    example("the picture and the links go from left to right in each language of the site", leftToRight),
    example("the language of the message is the first input, because the hint of From depends on it", languageFirst),
    example(
      "the button for the language of the site has a globe, and opens a pop-up with all its languages",
      siteLanguage
    ),
    example("the form has its own address with no names, also after a link that nobody can read", formAddress),
    example("Enter goes from From to To, and then to the greeting or to the button of a card with no name", enterOrder),
    example("To is off while the checkbox for a card with no name is selected", withoutName),
    example("with no name, the form shows the New Year greeting and keeps its words together", previewWithoutName),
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
    example("the English and the Korean card have the approved buttons", approvedButtons),
    example("a card in another language than the site has its own buttons and places", ownButtons),
    example("the sender goes back to the link with a button in the language of the card, or of the site", backToLink),
    example("a screen reader gets the message at the end, and not before", message),
    example("a browser that cannot draw shows the message as a text", letter),
    example("the letter keeps the words together in a language with no spaces between them", letterPieces),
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

  /** The hint follows the language of the message, because this language can add its own words to the name. */
  def fromHint: Result = {
    def hint(site: String, message: String): Option[String] =
      (SiteLanguage.parse(site), Language.parse(message)).flatMapN { (siteLanguage, language) =>
        val page = html(home.copy(site = siteLanguage), Msg.MessageLanguageChosen(language))
        "<input[^>]*>"
          .r
          .findAllIn(page)
          .toList
          .find(input => attributeOf("id")(input).contains_(Ids.From))
          .flatMap(attributeOf("placeholder"))
      }
    val asTyped                                             = "How you sign the card"
    Result.all(
      List(
        hint("en", "en") ==== "Example: Love, Noah".some,
        hint("en", "fr") ==== "Your name".some,
        hint("en", "ko") ==== asTyped.some,
        hint("en", "ja") ==== asTyped.some,
        hint("en", "ru") ==== asTyped.some,
        hint("ko", "ko") ==== "예: 민준 드림, 민준이가".some,
        hint("ko", "en") ==== "카드에 넣을 서명".some,
        hint("ko", "ja") ==== "카드에 넣을 서명".some,
        hint("ko", "fr") ==== "내 이름".some,
        // The French card adds a closing, so the French site asks for the name also then. The German card adds nothing.
        hint("fr", "fr") ==== SiteLanguage.parse("fr").map(_.texts.form.fromHint),
        hint("fr", "de") ==== SiteLanguage.parse("fr").map(_.texts.form.fromHintAsTyped),
        hint("de", "de") ==== SiteLanguage.parse("de").flatMap(_.texts.form.fromHintExample),
      )
    )
  }

  /** The page takes its direction from the language of the site. A canvas gives its direction to its texts, and the signs in the
    * drawing are Korean. A link is wrong when its slashes and its `#` move.
    */
  def leftToRight: Result = SiteLanguage.parse("ar").fold(Result.failure) { arabic =>
    val page     = sharePage(arabic)
    val elements = "<(?:canvas|input)[^>]*>".r.findAllIn(page).toList
    elements.map(element => (attributeOf("id")(element), attributeOf("dir")(element))) ====
      List(Ids.Picture, Ids.ShareUrl, Ids.OtherUrl).map(id => (id.some, "ltr".some))
  }

  def languageFirst: Result = {
    val page = html(home, Msg.ToTyped("Emma"))
    val ids  = List(Ids.MessageLanguage, Ids.From, Ids.To, Ids.WithoutName, Ids.greeting(card.language.defaultGreeting))
    ids.map(id => page.indexOf(s"""id="$id"""")) match {
      case found => Result.all(List(found.filter(_ < 0) ==== Nil, found ==== found.sorted))
    }
  }

  def siteLanguage: Result = {
    def popUp(target: LanguageTarget): String = {
      val page = html(home, Msg.OpenLanguages(target))
      page.drop(page.indexOf("<dialog"))
    }
    val texts                                 = Languages.English.texts
    val button = "<button[^>]*>".r.findAllIn(html(home)).toList.filter(attributeOf("id")(_).contains_(Ids.SiteLanguage))
    val globe  = """<span class="globe" aria-hidden="true">"""
    Result.all(
      List(
        // The visible name of the language is in the label.
        button.flatMap(attributeOf("aria-label")) ==== List("Language: English"),
        button.flatMap(attributeOf("aria-haspopup")) ==== List("dialog"),
        hasNot(html(home), "<select"),
        "role=\"option\"".r.findAllIn(popUp(LanguageTarget.Site)).length ==== Languages.sites.length,
        has(popUp(LanguageTarget.Site), ">" + texts.page.language + "</h2>"),
        has(popUp(LanguageTarget.Message), ">" + texts.form.messageLanguage + "</h2>"),
        // Only the language of the site has a globe, so that nobody takes one for the other.
        has(popUp(LanguageTarget.Site), globe),
        hasNot(popUp(LanguageTarget.Message), globe),
      )
    )
  }

  /** With no `action`, the address of the form is the address of the page, and the Google tag can send it. */
  def formAddress: Result = Result.all(
    List(html(home), html(ready(Route.BrokenCard))).map(page =>
      "<form[^>]*>".r.findAllIn(page).toList.map(attributeOf("action")) ==== List("./".some)
    )
  )

  def enterOrder: Result =
    (attributes(EnterKey.NextId, Msg.FromTyped("Noah"), Msg.ToTyped("Emma")).take(2) ====
      List(Ids.To.some, Ids.greeting(Languages.English.language.defaultGreeting).some)).and(
      attributes(EnterKey.NextId, Msg.FromTyped("Noah"), Msg.WithoutNameSet(true)) ====
        List(Ids.WithoutName.some, Ids.greeting(Languages.English.language.defaultGreeting).some, Ids.MakeCard.some)
    )

  def withoutName: Result = {
    val disabled =
      "<input[^>]*>".r.findAllIn(html(home, Msg.WithoutNameSet(true))).toList.filter(_.contains(" disabled"))
    disabled.flatMap(attributeOf("id")) ==== List(Ids.To)
  }

  def previewWithoutName: Result = {
    def preview(code: String): Option[String] = Language.parse(code).flatMap { language =>
      val page = html(home, Msg.MessageLanguageChosen(language), Msg.WithoutNameSet(true))
      """<fieldset class="greet"[^>]*>.*?<p[^>]*>(.*?)</p>""".r.findFirstMatchIn(page).map(_.group(1))
    }
    Result.all(
      List(
        preview("en") ==== Some("Happy New Year!"),
        preview("ko") ==== Some("새해 복 많이 받으세요!"),
        preview("ja") ==== Some(piecesOf("あけまして", "おめでとう", "ございます")),
      )
    )
  }

  /** Pieces with no space between them. */
  private def piecesOf(texts: String*): String = texts.map(text => s"""<span class="piece">$text</span>""").mkString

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
    val texts                                               = Languages.English.language.buttons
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
    def buttonOf(page: String): List[String] =
      s"""<button[^>]* id="${Ids.Again}"[^>]*>([^<]*)</button>""".r.findAllMatchIn(page).map(_.group(1)).toList
    Result.all(List(buttonOf(at(CardTime.End)) ==== List("Watch again"), buttonOf(at(CardTime.Dawn)) ==== Nil))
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
        has(seoul, Languages.English.language.buttons.skip),
        has(html(ready(Route.Card(koreanCard))), korean.language.buttons.tap),
        has(page(1.0), korean.language.buttons.skip),
        has(page(CardTime.End), korean.language.buttons.again),
        has(page(CardTime.End), korean.language.buttons.sendYourOwn),
      )
    )
  }

  /** The texts of the buttons on a card at each stage. */
  private def buttonsOf(shown: NewYearCard, t: Double): List[String] = {
    val page = html(ready(Route.Card(shown)), Msg.CardMoved(if (t < 0.0) CardMoment.Start else CardMoment.at(t)))
    "<button[^>]*>(?:<span[^>]*>)?([^<]*)<".r.findAllMatchIn(page).map(_.group(1)).toList.filter(_.nonEmpty)
  }

  def approvedButtons: Result = Language.parse("ko").fold(Result.failure) { korean =>
    def all(shown: NewYearCard): List[List[String]] =
      List(-1.0, 1.0, CardTime.Dawn, CardTime.End).map(buttonsOf(shown, _))
    Result.all(
      List(
        all(card) ==== List(List("Tap the rocket"), List("Skip"), Nil, List("Watch again", "Send your own")),
        all(card.copy(language = korean)) ====
          List(List("로켓을 눌러 보세요"), List("건너뛰기"), Nil, List("다시 보기", "나도 보내기")),
      )
    )
  }

  /** A language that goes from right to left. */
  private val arabic: Language = Languages
    .English
    .language
    .copy(
      code = "ar",
      nativeName = "العربية",
      places = PlacesTexts("سيدني، أستراليا", "سيول، كوريا الجنوبية", "لندن، المملكة المتحدة"),
      buttons = ButtonsTexts("انقر على الصاروخ", "تخطي", "شاهد مرة أخرى", "أرسل بطاقتك"),
    )

  /** The elements with this text, with their attributes. */
  private def elementsWith(page: String, name: String, text: String): List[String] =
    s"<$name[^>]*>(?:<span[^>]*>)?${java.util.regex.Pattern.quote(text)}<".r.findAllIn(page).toList

  def ownButtons: Result = {
    val shown                   = card.copy(language = arabic)
    def page(t: Double): String = html(ready(Route.Card(shown)), Msg.CardMoved(CardMoment.at(t)))
    def inArabic(page: String, name: String, text: String): Result = {
      val found = elementsWith(page, name, text)
      Result.all(
        List(
          found.length ==== 1,
          found.flatMap(attributeOf("lang")) ==== List("ar"),
          found.flatMap(attributeOf("dir")) ==== List("rtl"),
          Result.assert(found.flatMap(attributeOf("style")).exists(_.contains("Playpen Sans Arabic"))).log(found.show),
        )
      )
    }
    val buttons                                                    = arabic.buttons
    val letter = html(ready(Route.Card(shown)).copy(picture = PictureState.Missing))
    Result.all(
      List(
        inArabic(html(ready(Route.Card(shown))), "button", buttons.tap),
        inArabic(page(1.0), "button", buttons.skip),
        inArabic(page(CardTime.End), "button", buttons.again),
        inArabic(page(CardTime.End), "button", buttons.sendYourOwn),
        inArabic(letter, "button", buttons.sendYourOwn),
        inArabic(page(1.0), "div", arabic.places.sydney),
        // The heading for a screen reader is in the language of the card too.
        headingOf(page(1.0)) ==== SiteLanguage
          .parse("ar")
          .toList
          .map(site => ("ar", site.texts.card.heading.fill("Emma"))),
      ) ++ List(html(ready(Route.Card(shown))), page(1.0), page(CardTime.End), letter).flatMap(shownPage =>
        List("Tap the rocket", "Skip", "Watch again", "Send your own").map(text => hasNot(shownPage, ">" + text + "<"))
      )
    )
  }

  /** The button in the card and at its end, for a card in this language. */
  private def backButtons(language: Language, text: String): Result = {
    val chosen    = List(Msg.FromTyped("Noah"), Msg.ToTyped("Emma"), Msg.MessageLanguageChosen(language), Msg.MakeCard)
    val (sent, _) = Update.all(home, chosen :+ Msg.VisitCard)
    val greeting  = language.greetingLike(card.language.defaultGreeting)
    val shown     = card.copy(language = language, to = card.to.map(_.copy(greeting = greeting)))
    val preview   = sent.copy(page = Page.Card(shown, CardMoment.Start))
    def buttonsIn(page: String): List[(Option[String], Option[String])] =
      elementsWith(page, "button", text).map(button => (attributeOf("lang")(button), attributeOf("dir")(button)))
    val site                                                            = home.siteOf(shown).language
    val expected = List((site.code.some, site.direction.code.some))
    Result.all(
      List(
        preview.preview.isDefined ==== true,
        buttonsIn(html(preview)) ==== expected,
        buttonsIn(html(preview, Msg.CardMoved(CardMoment.at(CardTime.End)))) ==== expected,
        hasNot(html(preview, Msg.CardMoved(CardMoment.at(CardTime.End))), language.buttons.sendYourOwn),
      )
    )
  }

  def backToLink: Result = SiteLanguage.parse("ar").fold(Result.failure) { site =>
    Result.all(
      List(
        backButtons(site.language, site.texts.card.backToLink),
        // The site has no texts in this language, so the button is in the language of the site.
        backButtons(arabic.copy(code = "xx"), "Back to the link"),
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
        has(page, ">Noah</p>"),
        hasNot(page, "From Noah"),
        has(page, "Send your own"),
        "<canvas[^>]*>".r.findAllIn(page).toList.flatMap(attributeOf("id")) ==== List(Ids.LetterPicture),
      )
    )
  }

  /** The content of the paragraph of the letter with this class. */
  private def letterText(code: String, name: String): Option[String] =
    Language.parse(code).flatMap { language =>
      val page = html(ready(Route.Card(card.copy(language = language))).copy(picture = PictureState.Missing))
      s"""<p class="$name"[^>]*>(.*?)</p>""".r.findFirstMatchIn(page).map(_.group(1))
    }

  def letterPieces: Result = Result.all(
    List(
      letterText("ja", "letter-new-year") ==== Some(piecesOf("あけまして", "おめでとう", "ございます")),
      // The space between the 2 parts of the sentence is between the pieces.
      letterText("th", "letter-wish") ==== Some(
        piecesOf("ขอให้สุขภาพที่ดีในวันนี้", "นำพาความสุขสู่วันพรุ่งนี้") + " " +
          piecesOf("และขอให้ทุกวันในปีใหม่", "เปี่ยมด้วยความหวังอันอบอุ่น")
      ),
      letterText("zh-Hans", "letter-new-year") ==== Some("新年快乐！"),
      // A browser finds the places for a new line at the spaces.
      letterText("en", "letter-new-year") ==== Some("Happy New Year!"),
      letterText("ko", "letter-new-year") ==== Some("새해 복 많이 받으세요!"),
    )
  )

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
    val messageOnly = korean.copy(code = "xx")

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
      (home, List(Msg.OpenLanguages(LanguageTarget.Message)), 1),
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
