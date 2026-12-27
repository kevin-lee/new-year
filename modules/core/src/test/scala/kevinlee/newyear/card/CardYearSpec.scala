package kevinlee.newyear.card

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object CardYearSpec extends Properties {

  override def tests: List[Test] = List(
    example("31 December 2026 is a Thursday, and 1 January 2027 is a Friday", year2027),
    example("the days of the week of other years", otherYears),
    example("each year of a link is a year of a card", parse),
    example("a new card has the latest year", latest),
  )

  def year2027: Result =
    (CardYear.Year2027.old, CardYear.Year2027.lastDay, CardYear.Year2027.firstDay) ====
      ((2026, Weekday.Thursday, Weekday.Friday))

  def otherYears: Result =
    List((2027, 12, 31), (2028, 1, 1), (2028, 2, 29), (2029, 1, 1), (2000, 1, 1)).map {
      case (year, month, day) => CardYear.weekday(year, month, day)
    } ==== List(Weekday.Friday, Weekday.Saturday, Weekday.Tuesday, Weekday.Monday, Weekday.Saturday)

  def parse: Result = Result.all(
    CardYear.all.map(year => CardYear.parse(year.number.toString) ==== Some(year)) ++
      List("", "2026", "02027", "2027 ").map(text => CardYear.parse(text) ==== None)
  )

  def latest: Result = CardYear.all.maxByOption(_.number) ==== CardYear.Latest.some
}
