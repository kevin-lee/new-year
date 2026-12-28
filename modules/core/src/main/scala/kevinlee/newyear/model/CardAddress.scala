package kevinlee.newyear.model

import cats.derived.*
import cats.{Eq, Show}

/** Where the link of a card has the names, and which page of the site it opens. */
enum CardAddress derives Eq, Show {

  /** The normal link: the first page, with the names after `#`. The web host does not receive them. */
  case AfterHash

  /** The page [[CardAddress.Page]], with the names in the query. It is for the apps whose preview opens the first page
    * with the normal link, for example LinkedIn and Discord. The web host receives the names.
    */
  case InQuery
}

object CardAddress {

  /** The page of [[CardAddress.InQuery]]. It is the same as the first page, but it does not tell an app that makes a
    * preview to open the first page (`og:url`). The web host finds `card.html` with no extension.
    */
  val Page: String = "card"

  /** The address of the first page, for a visitor on any page of the site. All pages are in the same folder. */
  def baseOf(origin: String, path: String): String = origin + path.take(path.lastIndexOf("/") + 1)

  extension (address: CardAddress) {

    /** `base` is the address of the first page. */
    def of(base: String, card: NewYearCard): String = address match {
      case CardAddress.AfterHash => base + Route.render(Route.Card(card))
      case CardAddress.InQuery => base + Page + Route.renderQuery(card)
    }
  }
}
