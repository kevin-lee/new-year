package kevinlee.newyear.model

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import io.circe.parser.decode
import io.circe.syntax.*
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.Language

import java.nio.charset.StandardCharsets
import java.util.Base64
import scala.util.Try

/** The page that the address asks for. */
enum Route derives Eq, Show {

  /** The page that asks for the names. */
  case Home

  case Card(card: NewYearCard)

  /** The address of a card that nobody can read, for example because a part of the link is missing. */
  case BrokenCard
}

/** The site has no server, so the link itself has the names. In the normal link, they are after `#`, and a browser does not
  * send that part to the web host. People keep these links, so [[Route.parse]] must read each link that [[Route.render]]
  * and [[Route.renderQuery]] ever made.
  *
  * A normal link is `#/<year>/<code>`. The code is Base64 (the kind for addresses) of a JSON list in UTF-8:
  * `[from, to, greeting, language]`. `to` and `greeting` are empty when there is no receiver.
  *
  * A link of [[CardAddress.InQuery]] has the query `?m=<code>`, with the code of [[LinkCode]] of the same list with the
  * year before it: `[year, from, to, greeting, language]`. A browser sends the query to the web host. Then the page moves
  * the query after `#`, `#?m=<code>`, because the Google tag sends the address of the page with its query.
  */
object Route {

  /** The part after `#` of the first page. */
  private val HomeHash: String = "#/"

  private val CardLink = "#/([0-9]{4})/(.*)".r

  /** How the part after `#` starts, when the page moved the query there. */
  private val MovedQuery: String = "#?"

  /** The parameter of the query with a card. */
  val CardParameter: String = "m"

  private def partsOf(card: NewYearCard): List[String] =
    List(
      card.from.value,
      card.to.fold("")(_.name.value),
      card.to.fold("")(_.greeting.id),
      card.language.code,
    )

  private def jsonOf(parts: List[String]): String = parts.asJson.noSpaces

  private def receiverIn(language: Language, to: String, greeting: String): Option[Option[Receiver]] =
    if (to.isEmpty && greeting.isEmpty) none[Receiver].some
    else (PersonName.fromInput(to), language.greeting(greeting)).mapN((name, found) => Receiver(name, found).some)

  private def cardOf(year: CardYear, parts: List[String]): Option[NewYearCard] = parts match {
    case List(from, to, greeting, code) =>
      for {
        sender   <- PersonName.fromInput(from)
        language <- Language.parse(code)
        receiver <- receiverIn(language, to, greeting)
      } yield NewYearCard(sender, receiver, language, year)
    case _ => none[NewYearCard]
  }

  private def cardIn(year: String, code: String): Option[NewYearCard] =
    for {
      known <- CardYear.parse(year)
      bytes <- Try(Base64.getUrlDecoder.decode(code)).toOption
      json  <- LinkCode.strictUtf8(bytes)
      parts <- decode[List[String]](json).toOption
      card  <- cardOf(known, parts)
    } yield card

  private def cardInQuery(code: String): Option[NewYearCard] =
    for {
      json  <- LinkCode.decode(code)
      parts <- decode[List[String]](json).toOption
      year  <- parts.headOption.flatMap(CardYear.parse)
      card  <- cardOf(year, parts.drop(1))
    } yield card

  private def routeOf(card: Option[NewYearCard]): Route = card.fold(Route.BrokenCard)(Route.Card.apply)

  def render(route: Route): String = route match {
    case Route.Home | Route.BrokenCard => HomeHash
    case Route.Card(card) =>
      val json = jsonOf(partsOf(card))
      val code = Base64.getUrlEncoder.withoutPadding.encodeToString(json.getBytes(StandardCharsets.UTF_8))
      s"#/${card.year.number}/$code"
  }

  /** The query with a card, for a link of [[CardAddress.InQuery]]. */
  def renderQuery(card: NewYearCard): String =
    "?" + CardParameter + "=" + LinkCode.encode(jsonOf(card.year.number.toString :: partsOf(card)))

  /** The code of the card in a query, which starts with `?`. Apps add their own parameters to a link. */
  private def codeIn(query: String): Option[String] =
    query.stripPrefix("?").split('&').toList.collectFirstSome { part =>
      Option.when(part.startsWith(CardParameter + "="))(part.drop(CardParameter.length + 1))
    }

  /** The page of an address, which can be the whole address or only its end from `?` or `#`. The part after `#` comes
    * first, because the application changes only that part when the visitor moves to another page.
    */
  def parse(address: String): Route = {
    val (beforeHash, hash) = address.span(_ =!= '#')
    hash match {
      case CardLink(year, code) => routeOf(cardIn(year, code))
      case HomeHash => Route.Home
      case _ =>
        val query = if (hash.startsWith(MovedQuery)) hash.drop(1) else beforeHash.dropWhile(_ =!= '?')
        codeIn(query).fold(Route.Home)(code => routeOf(cardInQuery(code)))
    }
  }
}
