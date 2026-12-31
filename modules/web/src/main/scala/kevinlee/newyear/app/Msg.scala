package kevinlee.newyear.app

import kevinlee.newyear.i18n.{Greeting, Language, SiteLanguage}
import kevinlee.newyear.model.Route

/** What the visitor or the browser did. */
enum Msg {
  case NoOp
  case CapabilitiesDetected(capabilities: Capabilities)
  case PictureMounted

  /** The browser cannot draw the card, the drawing failed later, or the browser took the picture away and did not give it back. */
  case PictureFailed
  case RouteChanged(route: Route)

  /** A page view is sent and the Google tag of each ID is ready, or the site has no Google tag. */
  case PageViewSent

  /** The visitor chose the language of the site. */
  case SiteLanguageChosen(site: SiteLanguage)

  // the form and the link
  case FromTyped(text: String)
  case ToTyped(text: String)

  /** The sender selected or cleared the checkbox for a card with no name. */
  case WithoutNameSet(selected: Boolean)
  case MessageLanguageChosen(language: Language)
  case GreetingChosen(greeting: Greeting)
  case MakeCard
  case QrDrawn(url: String, picture: String)

  /** The link does not fit in a QR code that a phone reads easily. */
  case QrTooLong(url: String)
  case LinkCopied(result: LinkCopy)

  /** The result for the link for LinkedIn and Discord. */
  case OtherLinkCopied(result: LinkCopy)

  /** The button of this copy showed the result for its full time. */
  case CopyTimeOver(number: CopyNumber)
  case SaveQr
  case ShareLink
  case VisitCard
  case ChangeNames

  // the pop-up with the languages of the site or of a message
  case OpenLanguages(target: LanguageTarget)
  case LanguageSearched(query: String)

  /** An arrow key moved the mark in the list, down with a positive number. */
  case LanguageMarkMoved(steps: Int)

  /** The Enter key in the search chose the language with the mark. */
  case MarkedLanguageChosen
  case CloseLanguages

  /** The browser closed the pop-up, after [[CloseLanguages]], a choice or the Escape key. */
  case LanguagesClosed

  // the card
  case RocketTapped
  case SkipCard
  case WatchAgain

  /** The animation came to another stage or another place. */
  case CardMoved(moment: CardMoment)
  case SendYourOwn
  case BackToLink

  // the pop-up with the libraries of the site
  case OpenBuiltWith
  case CloseBuiltWith

  /** The browser closed the pop-up, after [[CloseBuiltWith]] or after the Escape key. */
  case BuiltWithClosed
}
