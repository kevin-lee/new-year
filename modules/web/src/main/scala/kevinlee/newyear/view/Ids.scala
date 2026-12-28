package kevinlee.newyear.view

import kevinlee.newyear.i18n.{Greeting, Language}

/** The ids of the elements that the application finds by id. */
object Ids {

  /** The canvas with the card, and the canvas above it for the fades with no motion. */
  val Picture: String = "picture"

  /** The canvas with the animal of the year, on the letter. */
  val LetterPicture: String = "letter-picture"

  /** The hidden heading of the letter. It gets the focus when the letter takes the place of the card. */
  val LetterTitle: String = "letter-title"

  val From: String            = "card-from"
  val To: String              = "card-to"
  val WithoutName: String     = "card-without-name"
  val MessageLanguage: String = "message-language"
  val MakeCard: String        = "make-card"
  val SiteLanguage: String    = "site-language"
  val ShareTitle: String      = "share-title"
  val ShareUrl: String        = "share-url"
  val OtherUrl: String        = "other-url"
  val OtherTitle: String      = "other-title"
  val OtherNote: String       = "other-note"

  /** The pop-up with the languages of a message: its title, the search and the list. */
  val LanguagesDialog: String = "languages-dialog"
  val LanguagesTitle: String  = "languages-title"
  val LanguageSearch: String  = "language-search"
  val LanguageList: String    = "language-list"

  /** A language in the list of the pop-up. */
  def messageLanguage(language: Language): String = MessageLanguage + "-" + language.code

  /** The choice of one way to start the message. */
  def greeting(greeting: Greeting): String = "card-greeting-" + greeting.id

  /** The buttons on the card. */
  val Rocket: String = "rocket"
  val Skip: String   = "skip"
  val Again: String  = "again"

  /** The button with the Scala logo, the pop-up that it opens, and the title of the pop-up. */
  val BuiltWithButton: String = "built-with-button"
  val BuiltWithDialog: String = "built-with"
  val BuiltWithTitle: String  = "built-with-title"

}
