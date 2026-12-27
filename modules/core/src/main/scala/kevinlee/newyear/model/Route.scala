package kevinlee.newyear.model

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import io.circe.parser.decode
import io.circe.syntax.*
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.Language

import java.nio.ByteBuffer
import java.nio.charset.{CodingErrorAction, StandardCharsets}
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

/** The site has no server, so the link itself has the names. They are after `#`, and a browser does not send that part to
  * the web host. People keep these links, so [[Route.parse]] must read each link that [[Route.render]] ever made.
  *
  * A link is `#/<year>/<code>`. The code is Base64 (the kind for addresses) of a JSON list in UTF-8:
  * `[from, to, greeting, language]`. `to` and `greeting` are empty when there is no receiver.
  */
object Route {

  /** The part after `#` of the first page. */
  private val HomeHash: String = "#/"

  private val CardLink = "#/([0-9]{4})/(.*)".r

  private def jsonOf(card: NewYearCard): String =
    List(
      card.from.value,
      card.to.fold("")(_.name.value),
      card.to.fold("")(_.greeting.id),
      card.language.code,
    ).asJson.noSpaces

  /** The text of these bytes in UTF-8, or nothing when they are not UTF-8. */
  private def strictUtf8(bytes: Array[Byte]): Option[String] =
    Try(
      StandardCharsets
        .UTF_8
        .newDecoder()
        .onMalformedInput(CodingErrorAction.REPORT)
        .onUnmappableCharacter(CodingErrorAction.REPORT)
        .decode(ByteBuffer.wrap(bytes))
        .toString
    ).toOption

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
      json  <- strictUtf8(bytes)
      parts <- decode[List[String]](json).toOption
      card  <- cardOf(known, parts)
    } yield card

  def render(route: Route): String = route match {
    case Route.Home | Route.BrokenCard => HomeHash
    case Route.Card(card) =>
      val code = Base64.getUrlEncoder.withoutPadding.encodeToString(jsonOf(card).getBytes(StandardCharsets.UTF_8))
      s"#/${card.year.number}/$code"
  }

  /** The page of an address, which can be the whole address or only its end from `#`. */
  def parse(address: String): Route = address.dropWhile(_ =!= '#') match {
    case CardLink(year, code) => cardIn(year, code).fold(Route.BrokenCard)(Route.Card.apply)
    case _ => Route.Home
  }
}
