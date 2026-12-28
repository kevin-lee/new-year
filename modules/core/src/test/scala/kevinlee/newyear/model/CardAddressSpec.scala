package kevinlee.newyear.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.NewYearGens
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.Languages

object CardAddressSpec extends Properties {

  override def tests: List[Test] = List(
    property("each kind of link opens its card", opensCard),
    property("only the link with the names in the query gives the card to the web host", sentToHost),
    example("the kinds of links have their addresses", addresses),
    example("the address of the first page is the same on each page of the site", base),
  )

  private val site: String = "https://new-year.kevinly.dev/"

  def opensCard: Property =
    for {
      card    <- NewYearGens.genCard.forAll
      address <- Gen.elementUnsafe(CardAddress.values.toList).forAll
    } yield Route.parse(address.of(site, card)) ==== Route.Card(card)

  def sentToHost: Property =
    for {
      card    <- NewYearGens.genCard.forAll
      address <- Gen.elementUnsafe(CardAddress.values.toList).forAll
    } yield {
      val sent     = address.of(site, card).takeWhile(_ =!= '#')
      val expected = address match {
        case CardAddress.AfterHash => site
        case CardAddress.InQuery => address.of(site, card)
      }
      sent ==== expected
    }

  def addresses: Result = {
    val card =
      NewYearCard(PersonName.unsafeFrom("Noah"), none[Receiver], Languages.English.language, CardYear.Year2027)
    CardAddress.values.toList.map(_.of(site, card)) ==== List(
      "https://new-year.kevinly.dev/#/2027/WyJOb2FoIiwiIiwiIiwiZW4iXQ",
      "https://new-year.kevinly.dev/card?m=NCNNsdq3lqrZdQOybxxI8FUnbQsmnD9sdUiVOtkp",
    )
  }

  def base: Result =
    List("/", "/index.html", "/card", "/card.html", "/new-year/", "/new-year/card")
      .map(CardAddress.baseOf("https://a.b", _)) ====
      List.fill(4)("https://a.b/") ++ List.fill(2)("https://a.b/new-year/")
}
