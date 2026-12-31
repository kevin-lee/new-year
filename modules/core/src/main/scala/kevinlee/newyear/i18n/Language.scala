package kevinlee.newyear.i18n

import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.newyear.card.{CardYear, Weekday}
import kevinlee.newyear.model.TextDirection

/** A way to start the message, for example `Dear {name},`. Each language has its own ones. A link has the id, so an id
  * must stay the same.
  */
final case class Greeting(id: String, text: Template) derives Eq, Show

/** The texts of the message. `newYearTall` and `wishTall` have the same words as `newYear` and `wish`, with the shorter lines
  * for a phone. `signature` has the name of the sender. It can be only the name, for example when the right words
  * around it depend on the receiver, such as `드림` or `가` in Korean, and `Love,` or `From` in English. Then the sender types
  * them.
  */
final case class MessageTexts(
  greetings: NonEmptyList[Greeting],
  newYear: LinedText,
  newYearTall: LinedText,
  wish: LinedText,
  wishTall: LinedText,
  signature: Template,
)

/** The names of the places, with the country. */
final case class PlacesTexts(sydney: String, seoul: String, london: String)

object PlacesTexts {
  extension (texts: PlacesTexts) {
    def all: List[String] = List(texts.sydney, texts.seoul, texts.london)
  }
}

/** The texts of the calendar: the months with the year, and the days of the week. */
final case class CalendarTexts(
  december: Template,
  january: Template,
  sunday: String,
  monday: String,
  tuesday: String,
  wednesday: String,
  thursday: String,
  friday: String,
  saturday: String,
  redSheepYear: Template,
)

object CalendarTexts {
  extension (texts: CalendarTexts) {
    def nameOf(day: Weekday): String = day match {
      case Weekday.Sunday => texts.sunday
      case Weekday.Monday => texts.monday
      case Weekday.Tuesday => texts.tuesday
      case Weekday.Wednesday => texts.wednesday
      case Weekday.Thursday => texts.thursday
      case Weekday.Friday => texts.friday
      case Weekday.Saturday => texts.saturday
    }

    /** All texts, with their placeholders. */
    def all: List[String] =
      List(texts.december, texts.january, texts.redSheepYear).map(_.value) ++
        Weekday.values.toList.map(texts.nameOf)

    /** The number of the year and its name in the East Asian calendar, which has a color and an animal. */
    def titleOf(year: CardYear): String = year match {
      case CardYear.Year2027 => texts.redSheepYear.fill(year.number.toString)
    }
  }
}

/** The buttons on a card that each receiver sees: the text at the rocket, the button that goes to the end, and the 2 buttons at
  * the end.
  */
final case class ButtonsTexts(tap: String, skip: String, again: String, sendYourOwn: String)

object ButtonsTexts {
  extension (texts: ButtonsTexts) {
    def all: List[String] = List(texts.tap, texts.skip, texts.again, texts.sendYourOwn)
  }
}

/** A language of a message. `code` is a language code such as `ko`, `englishName` is the English name of the language, and
  * `nativeName` is its name in the language itself. The texts come from the files in the folder `i18n`, see `Languages`.
  */
final case class Language(
  code: String,
  englishName: String,
  nativeName: String,
  spacing: WordSpacing,
  message: MessageTexts,
  places: PlacesTexts,
  calendar: CalendarTexts,
  buttons: ButtonsTexts,
)

object Language {

  /** Each language has 1 file, and its code is the name of the file. */
  given languageEq: Eq[Language] = Eq.by(_.code)

  given languageShow: Show[Language] = Show.show(_.code)

  def parse(code: String): Option[Language] = Languages.all.find(_.code === code)

  extension (language: Language) {

    /** The direction of the language, from its name in the language itself. */
    def direction: TextDirection = TextDirection.of(language.nativeName)

    /** The pieces of a text of the message on a page, where the browser starts the new lines. A new line can start between 2
      * pieces. A browser finds the words at the spaces, so only a language with no spaces between them can have more than 1 piece.
      */
    def piecesOf(text: LinedText): List[String] = language.spacing match {
      case WordSpacing.Spaced => List(text.plain)
      case WordSpacing.Joined => text.pieces
    }

    /** Whether the card adds no words to the name of the sender. */
    def showsSenderAsTyped: Boolean = language.message.signature.isOnlyPlaceholder

    def defaultGreeting: Greeting = language.message.greetings.head

    def greeting(id: String): Option[Greeting] = language.message.greetings.find(_.id === id)

    /** The greeting of this language that fits best in place of `other`: the one with the same id, or the default one. */
    def greetingLike(other: Greeting): Greeting = language.greeting(other.id).getOrElse(language.defaultGreeting)
  }
}
