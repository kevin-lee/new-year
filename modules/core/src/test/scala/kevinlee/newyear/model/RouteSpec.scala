package kevinlee.newyear.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.NewYearGens
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.{Greeting, Language, Languages}

import java.nio.charset.StandardCharsets
import java.util.Base64

object RouteSpec extends Properties {

  override def tests: List[Test] = List(
    property("a link gives back its card, with names in any script", roundTrip),
    property("a link has only characters that an address does not escape", plainAddress),
    example("the links that people already have stay readable", knownLinks),
    example("a broken link is a broken card", broken),
    property("a link that lost its end is not a card of other names", cutLink),
    example("each other address is the home page", home),
    example("only the part after # has the card", wholeAddress),
  )

  private def code(json: String): String =
    "#/2027/" + Base64.getUrlEncoder.withoutPadding.encodeToString(json.getBytes(StandardCharsets.UTF_8))

  private val english: Language = Languages.English.language

  /** The greeting with this id. With a wrong id, it is a greeting that no link has, so the test fails. */
  private def greeting(language: Language, id: String): Greeting =
    language.greeting(id).getOrElse(Greeting("no greeting " + id, language.defaultGreeting.text))

  private def card(language: Language, from: String, to: Option[(String, String)]): Route =
    Route.Card(
      NewYearCard(
        PersonName.unsafeFrom(from),
        to.map { case (name, id) => Receiver(PersonName.unsafeFrom(name), greeting(language, id)) },
        language,
        CardYear.Year2027,
      )
    )

  def roundTrip: Property =
    for {
      card <- NewYearGens.genCard.forAll
    } yield Route.parse(Route.render(Route.Card(card))) ==== Route.Card(card)

  def plainAddress: Property =
    for {
      card <- NewYearGens.genCard.forAll
      link = Route.render(Route.Card(card))
    } yield Result.assert(link.matches("#/[0-9]{4}/[A-Za-z0-9_-]+")).log(link)

  // Do not change these texts. A change breaks the links that people sent.
  def knownLinks: Result = Language.parse("ko").fold(Result.failure) { korean =>
    val links = List(
      "#/2027/WyJOb2FoIiwiRW1tYSIsImRlYXIiLCJlbiJd" -> card(english, "Noah", ("Emma", "dear").some),
      code("""["Noah","Emma","name","en"]""")       -> card(english, "Noah", ("Emma", "name").some),
      code("""["Noah","","","en"]""")               -> card(english, "Noah", none),
      code("""["케빈","지우","to","ko"]""")             -> card(korean, "케빈", ("지우", "to").some),
      code("""["케빈","할머니","respectful","ko"]""")    -> card(korean, "케빈", ("할머니", "respectful").some),
      code("""["Zoë 🎆","","","ko"]""")             -> card(korean, "Zoë 🎆", none),
    )
    Result.all(links.flatMap {
      case (link, route) => List(Route.parse(link) ==== route, Route.render(route) ==== link)
    })
  }

  def broken: Result = Result.all(
    List(
      "#/2027/",
      "#/2027/%%%",
      "#/2027/abc",
      "#/2027/__79",
      // A year with no card.
      "#/1999/WyJOb2FoIiwiRW1tYSIsImRlYXIiLCJlbiJd",
      code("no json"),
      code("[]"),
      code("""["Noah"]"""),
      code("""["","","","en"]"""),
      code("""["Noah","Emma","","en"]"""),
      code("""["Noah","","dear","en"]"""),
      code("""["Noah","Emma","other","en"]"""),
      code("""["Noah","Emma","dear","ko"]"""),
      code("""["Noah","Emma","dear","xx"]"""),
      code("""["Noah","Emma","dear","en","more"]"""),
      code("[1,2,3,4]"),
      code("""{"a":1}"""),
    ).map(hash => Route.parse(hash) ==== Route.BrokenCard)
  )

  def cutLink: Property =
    for {
      card <- NewYearGens.genCard.forAll
      link = Route.render(Route.Card(card))
      lost <- Gen.int(Range.linear(2, link.length - "#/2027/".length)).forAll
    } yield Route.parse(link.dropRight(lost)) ==== Route.BrokenCard

  def home: Result = Result.all(
    List("", "#", "#/", "#/x/abc", "#top", "?", "?x=1", "#/20270/abc").map(hash => Route.parse(hash) ==== Route.Home)
  )

  def wholeAddress: Result = {
    val link = Route.render(card(english, "Noah", none))
    Result.all(
      List(
        Route.parse("https://new-year.kevinly.dev/" + link) ==== card(english, "Noah", none),
        Route.parse("https://new-year.kevinly.dev/?fbclid=a" + link) ==== card(english, "Noah", none),
        Route.parse("https://new-year.kevinly.dev/?a=/2027/abc") ==== Route.Home,
      )
    )
  }
}
