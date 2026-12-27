package kevinlee.newyear.card

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}

/** The animal of a year in the East Asian calendar. The calendar page shows it, so each one needs its own drawing. */
enum YearAnimal derives Eq, Show {
  case Sheep
}

enum Weekday derives Eq, Show {
  case Sunday
  case Monday
  case Tuesday
  case Wednesday
  case Thursday
  case Friday
  case Saturday
}

/** The new year of a card. A link has it, so a card for an old year still shows that year.
  *
  * For the card of a later year, add it here with its animal. The compiler then shows the place that needs the drawing.
  */
enum CardYear(val number: Int, val animal: YearAnimal) derives Eq, Show {
  case Year2027 extends CardYear(2027, YearAnimal.Sheep)
}

object CardYear {

  val all: List[CardYear] = CardYear.values.toList

  /** The year of a new card. */
  val Latest: CardYear = CardYear.Year2027

  def parse(text: String): Option[CardYear] = all.find(_.number.toString === text)

  /** The day of the week in the Gregorian calendar. The browser build has no Java function for it. */
  private[card] def weekday(year: Int, month: Int, day: Int): Weekday = {
    val shifted = if (month < 3) year - 1 else year
    val offsets = List(0, 3, 2, 5, 0, 3, 5, 1, 4, 6, 2, 4)
    val index   =
      (shifted + shifted / 4 - shifted / 100 + shifted / 400 + offsets.lift(month - 1).getOrElse(0) + day) % 7
    Weekday.fromOrdinal(index)
  }

  extension (year: CardYear) {
    def old: Int = year.number - 1

    /** The day of the week of the last day of the old year. */
    def lastDay: Weekday = weekday(year.old, 12, 31)

    /** The day of the week of the first day of the new year. */
    def firstDay: Weekday = weekday(year.number, 1, 1)
  }
}
