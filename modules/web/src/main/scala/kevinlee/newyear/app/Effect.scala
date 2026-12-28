package kevinlee.newyear.app

import cats.derived.*
import cats.{Eq, Show}
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.{Language, SiteLanguage}
import kevinlee.newyear.model.{NewYearCard, Route}
import kevinlee.newyear.site.TrackedPage

/** What the application asks the browser to do, as data. [[Update]] gives these values, and `Main`
  * runs them. So the tests of [[Update]] need no browser.
  */
enum Effect derives Eq, Show {
  case MountPicture

  /** Hides the loading screen that `index.html` shows from the start. */
  case EndLoading
  case Go(route: Route)
  case SetTitle(title: String)

  /** Tells the browser the language of the page, and changes the texts of the loading screen. */
  case ShowSiteLanguage(site: SiteLanguage)
  case StoreSiteLanguage(site: SiteLanguage)
  case Focus(id: String)

  /** Moves the focus after the browser drew the page with the last change, because the element can be new. */
  case FocusWhenDrawn(id: String)

  /** As [[FocusWhenDrawn]], but only when no control has the focus. So it does not take the focus from a control that the
    * visitor chose.
    */
  case FocusWhenFree(id: String)

  /** Shows a `<dialog>` in front of the page. The page behind it then gets no click and no focus. */
  case ShowDialog(id: String)

  /** Shows a `<dialog>`, and scrolls its list to the element `shown`. */
  case ShowDialogAt(id: String, shown: String)
  case HideDialog(id: String)

  /** Scrolls a list until the element is in view. */
  case ScrollTo(id: String)

  /** Sends a page view to Google Analytics. A [[TrackedPage]] has no names, so Google does not get them. */
  case TrackPageView(base: String, page: TrackedPage)

  // the card
  /** Prepares the picture: the calendar in this language, and the message in the sunrise when there is a card. */
  case ShowCard(language: Language, card: Option[NewYearCard])
  case StartCard

  /** Continues at the sunrise. */
  case SkipToSunrise

  /** Goes back to the rocket that waits, with no sound. */
  case ResetCard

  /** Draws the animal of the year on the letter, which a browser shows when it cannot draw the card. */
  case DrawLetter(year: CardYear)

  // the link
  case DrawQr(url: String)
  case SaveQr(url: String)

  /** Waits, and then sends [[Msg.CopyTimeOver]] with this number. */
  case ResetCopy(number: CopyNumber)
  case ShareLink(title: String, url: String)
}
