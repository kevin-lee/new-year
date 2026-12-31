package kevinlee.newyear.app

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.newyear.card.{CardStage, CardTime, CardYear, PlaceLabel}
import kevinlee.newyear.i18n.{Greeting, Language, SiteLanguage}
import kevinlee.newyear.model.{NewYearCard, PersonName, Receiver, Route}
import refined4s.*
import refined4s.modules.cats.derivation.*

import scala.scalajs.js.JSStringOps.*
import scala.scalajs.js.UnicodeNormalizationForm

/** What the browser can do. */
final case class Capabilities(webgl: Boolean, canShare: Boolean) derives Eq, Show

/** Who chose the language of the message in the form. */
enum LanguageChoice derives Eq, Show {

  /** Nobody chose it, so it is the language of the site, and it changes with it. */
  case FollowsSite

  /** The sender chose it, or the form is the one of a link. A change of the language of the site does not change it. */
  case Chosen
}

/** What the sender typed and chose. `language` is the language of the message, and `greeting` is one of its greetings.
  * `withoutName` is true when the sender selected a card with no name. The typed name stays in `to`, but the card does not
  * have it. `checked` is true after the sender pressed the button, and then the form shows what is missing.
  */
final case class CardForm(
  from: String,
  to: String,
  withoutName: Boolean,
  language: Language,
  languageChoice: LanguageChoice,
  greeting: Greeting,
  checked: Boolean,
) derives Eq,
      Show

object CardForm {

  /** A new form with no names. The message starts in `site`, the language of the site. */
  def empty(site: Language): CardForm =
    CardForm("", "", withoutName = false, site, LanguageChoice.FollowsSite, site.defaultGreeting, checked = false)

  /** The name in a typed text. Some devices type "é" as "e" and an accent, or "한" as 3 letters. The
    * composed form of Unicode (NFC) makes them 1 character, so the link is short and always the same.
    */
  private def nameOf(typed: String): Option[PersonName] =
    PersonName.fromInput(typed.normalize(UnicodeNormalizationForm.NFC))

  def of(card: NewYearCard): CardForm = CardForm(
    card.from.value,
    card.to.fold("")(_.name.value),
    withoutName = card.to.isEmpty,
    card.language,
    LanguageChoice.Chosen,
    card.to.fold(card.language.defaultGreeting)(_.greeting),
    checked = false,
  )

  extension (form: CardForm) {
    def sender: Option[PersonName]   = CardForm.nameOf(form.from)
    def receiver: Option[PersonName] = if (form.withoutName) none[PersonName] else CardForm.nameOf(form.to)

    /** Whether the sender still has to type a name in To or to select a card with no name. */
    def receiverMissing: Boolean = form.receiver.isEmpty && !form.withoutName

    /** The card, when the form has everything that it needs. */
    def card: Option[NewYearCard] =
      form
        .sender
        .filterNot(_ => form.receiverMissing)
        .map(NewYearCard(_, form.receiver.map(Receiver(_, form.greeting)), form.language, CardYear.Latest))

    private def in(next: Language): CardForm = form.copy(language = next, greeting = next.greetingLike(form.greeting))

    /** The form after the sender chose a language for the message. */
    def withChosen(next: Language): CardForm = form.in(next).copy(languageChoice = LanguageChoice.Chosen)

    /** The form after a change of the language of the site. */
    def withSite(next: Language): CardForm = form.languageChoice match {
      case LanguageChoice.FollowsSite => form.in(next)
      case LanguageChoice.Chosen => form
    }
  }
}

/** The state of the button that copies the link. */
enum LinkCopy derives Eq, Show {
  case Ready
  case Copied

  /** The browser refused the clipboard. The link is selected then, so that the visitor can copy it. */
  case Selected
}

type CopyNumber = CopyNumber.Type

/** The number of a copy. Each copy gets the next number, also when it is a copy of another link. So the timer of an older
  * copy never has the number of a newer one.
  */
object CopyNumber extends Newtype[Int], CatsEqShow[Int] {

  /** The number before the first copy. No timer has it. */
  val NoCopy: CopyNumber = CopyNumber(0)

  extension (number: CopyNumber) {
    def next: CopyNumber = CopyNumber(number.value + 1)
  }
}

/** The link for the apps whose preview opens the first page with the normal link. `copyNumber` is the number of its last
  * copy.
  */
final case class OtherLink(url: String, copy: LinkCopy, copyNumber: CopyNumber) derives Eq, Show

/** The QR code of a link. */
enum QrPicture derives Eq, Show {

  /** The browser did not draw it yet. */
  case Drawing

  /** The picture, as an address with the data in it. */
  case Ready(picture: String)

  /** The link has too many characters for a QR code that a phone reads easily, for example with 40 family emoji in each
    * name.
    */
  case TooLong
}

/** A link to share: the address, and its QR code. `other` is the second link of the page. `copyNumber` is the number of the
  * last copy of `url`.
  */
final case class SharedLink(
  card: NewYearCard,
  url: String,
  other: OtherLink,
  qr: QrPicture,
  copy: LinkCopy,
  copyNumber: CopyNumber,
) derives Eq,
      Show

object SharedLink {
  extension (link: SharedLink) {

    /** The link with no result of an older copy. */
    def withNoCopy: SharedLink =
      link.copy(copy = LinkCopy.Ready, other = link.other.copy(copy = LinkCopy.Ready))

    /** The link after the time of the copy with this `number`. A button with a newer copy keeps its result. */
    def withCopyOver(number: CopyNumber): SharedLink = {
      val other = link.other
      link.copy(
        copy = if (link.copyNumber === number) LinkCopy.Ready else link.copy,
        other = if (other.copyNumber === number) other.copy(copy = LinkCopy.Ready) else other,
      )
    }
  }
}

/** What the card shows now. `label` is nothing between the places. */
final case class CardMoment(stage: CardStage, label: Option[PlaceLabel]) derives Eq, Show

object CardMoment {
  val Start: CardMoment = CardMoment(CardStage.Waiting, CardTime.labelAt(0.0))

  def at(t: Double): CardMoment = CardMoment(CardTime.stageAt(t), CardTime.labelAt(t))
}

enum Page derives Eq, Show {

  /** The form. `broken` is true when the visitor came with a link that nobody can read. */
  case Ask(broken: Boolean)

  /** The link and the QR code. */
  case Share(link: SharedLink)

  case Card(card: NewYearCard, moment: CardMoment)
}

/** The state of the canvas with the card. */
enum PictureState derives Eq, Show {
  case Loading
  case Ready

  /** The browser cannot draw the card. The pages then show without it, and the message is a text. */
  case Missing
}

/** `base` is the address of the site. `site` is the language of the site for this visitor. A card shows the site in its own
  * language, see `shownSite`. `sent` is the link of the sender who looks at the own card. `answered` is the last card whose
  * receiver went on to the form. `titleHasName` is false until Google Analytics can no longer read the title of the browser tab.
  * `builtWithOpen` is true while the pop-up with the libraries of the site shows, and `languagePicker` is there while the
  * pop-up with the languages of a message shows. `lastCopy` is the number of the last copy of any link.
  */
final case class Model(
  base: String,
  site: SiteLanguage,
  page: Page,
  sent: Option[SharedLink],
  answered: Option[NewYearCard],
  form: CardForm,
  capabilities: Option[Capabilities],
  picture: PictureState,
  titleHasName: Boolean,
  builtWithOpen: Boolean,
  languagePicker: Option[LanguagePicker],
  lastCopy: CopyNumber,
) derives Eq,
      Show

object Model {

  /** The first model. `base` is the address of the site with no query and no `#` part. */
  def initial(base: String, site: SiteLanguage, route: Route): Model = Model(
    base = base,
    site = site,
    page = pageOf(route),
    sent = none[SharedLink],
    answered = none[NewYearCard],
    form = CardForm.empty(site.language),
    capabilities = none[Capabilities],
    picture = PictureState.Loading,
    titleHasName = false,
    builtWithOpen = false,
    languagePicker = none[LanguagePicker],
    lastCopy = CopyNumber.NoCopy,
  )

  def pageOf(route: Route): Page = route match {
    case Route.Home => Page.Ask(broken = false)
    case Route.BrokenCard => Page.Ask(broken = true)
    case Route.Card(card) => Page.Card(card, CardMoment.Start)
  }

  extension (model: Model) {

    /** The page that shows. Until the canvas is there or failed, the visitor sees only the loading screen. */
    def shownPage: Option[Page] = model.picture match {
      case PictureState.Loading => none[Page]
      case PictureState.Ready | PictureState.Missing => model.page.some
    }

    /** The card on the page, when it shows. */
    def card: Option[NewYearCard] = model.page match {
      case Page.Card(card, _) => card.some
      case Page.Ask(_) | Page.Share(_) => none[NewYearCard]
    }

    /** The card of the letter, when the browser cannot draw the card and the page shows the letter. */
    def letter: Option[NewYearCard] = model.picture match {
      case PictureState.Missing => model.card
      case PictureState.Loading | PictureState.Ready => none[NewYearCard]
    }

    /** The link of the card on the page, when the sender looks at their own card. */
    def preview: Option[SharedLink] = model.card.flatMap(card => model.sent.filter(_.card === card))

    /** The language of the titles of a card. It is the language of the card, because the sender chose it for the receiver.
      * When the site has no texts in this language, it is the language of the site. The buttons on a card have their texts in
      * each language.
      */
    def siteOf(card: NewYearCard): SiteLanguage = SiteLanguage.parse(card.language.code).getOrElse(model.site)

    /** The language of the site on the page of now. A card shows it in the language of the card, because the receiver
      * understands that one. The language of the browser can be another one, for example the one of the sender.
      */
    def shownSite: SiteLanguage = model.card.fold(model.site)(model.siteOf)

    /** The language of the card: the one in the link, or the one that the sender chose so far. */
    def messageLanguage: Language = model.card.fold(model.form.language)(_.language)
  }
}
