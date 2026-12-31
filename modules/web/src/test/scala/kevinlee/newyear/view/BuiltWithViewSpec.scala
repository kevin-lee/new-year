package kevinlee.newyear.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.app.{CardMoment, Model, Msg, PictureState, Update}
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.{Languages, SiteLanguage, SiteTexts}
import kevinlee.newyear.model.{NewYearCard, PersonName, Receiver, Route}
import kevinlee.newyear.site.{BuiltWith, Site, StackGroup, StackLogo}

/** Tests of the HTML of the Built with Scala button and of its pop-up. */
object BuiltWithViewSpec extends Properties {

  override def tests: List[Test] = List(
    example("the form and the link show the badge with the logo and the words", badge),
    example("the card shows only the logo, and its button has a label", logoOnly),
    example("the loading screen and the animation have no button", noButton),
    example("the letter has the button, also when the picture failed while the card played", letterButton),
    example("the pop-up shows only while it is open", popUpOnlyOpen),
    example("the pop-up lists each item with its text and a link that opens in a new tab", lists),
    example("each item has its logo before its name, in the same link", itemLogos),
    example("the pop-up has a link to the source code, with the GitHub logo and its words", sourceLink),
    example("the badge and the pop-up are in the language of the site", korean),
    example("on a card, the button and the pop-up are in the language of the card", inLanguageOfCard),
    example(
      "a site with no texts about the libraries shows the English ones, and tells their language",
      englishLibraries
    ),
    example("a click outside the pop-up closes it, and a click in it does not", clicks),
  )

  private val texts: SiteTexts = Languages.English.texts

  private val card: NewYearCard =
    NewYearCard(PersonName.unsafeFrom("Kevin"), none[Receiver], Languages.English.language, CardYear.Latest)

  private def ready(route: Route): Model =
    Model.initial("https://new-year.kevinly.dev/", Languages.English, route).copy(picture = PictureState.Ready)

  private val form: Model    = ready(Route.Home)
  private val waiting: Model = ready(Route.Card(card))

  private def after(model: Model, msgs: Msg*): Model = {
    val (last, _) = Update.all(model, msgs.toList)
    last
  }

  private def html(model: Model): String = PageView.view(model).toString

  private def count(text: String, part: String): Int = text.sliding(part.length).count(_ === part)

  private val button: String = "id=\"" + Ids.BuiltWithButton + "\""

  private def has(text: String, part: String): Result = Result.assert(text.contains(part)).log(text + " has no " + part)

  private def hasNot(text: String, part: String): Result =
    Result.assert(!text.contains(part)).log(text + " has " + part)

  /** What both kinds of the button have. */
  private def common(page: String): List[Result] = List(
    count(page, button) ==== 1,
    has(page, "aria-label=\"" + texts.builtWith.hint + "\""),
    has(page, "aria-haspopup=\"dialog\""),
    has(page, "src=\"assets/scala-logo.svg\""),
  )

  def badge: Result = {
    val link = after(form, Msg.FromTyped("Kevin"), Msg.WithoutNameSet(true), Msg.MakeCard)
    Result.all(List(form, link).map(html).flatMap { page =>
      has(page, ">Built with Scala<") :: has(page, ">Scala 3 · Scala.js · Tyrian<") :: common(page)
    })
  }

  def logoOnly: Result = {
    val page = html(waiting)
    Result.all(hasNot(page, ">Built with Scala<") :: hasNot(page, "Tyrian") :: common(page))
  }

  def noButton: Result = Result.all(
    List(
      form.copy(picture = PictureState.Loading),
      waiting.copy(picture = PictureState.Loading),
      after(waiting, Msg.CardMoved(CardMoment.at(5.0))),
    ).map(model => count(html(model), button) ==== 0)
  )

  def letterButton: Result =
    count(html(after(waiting, Msg.CardMoved(CardMoment.at(5.0)), Msg.PictureFailed)), button) ==== 1

  /** The receiver understands the language of the card. The browser can have another one, for example the one of the sender. */
  def inLanguageOfCard: Result = SiteLanguage.parse("fr").fold(Result.failure) { french =>
    val page = html(after(ready(Route.Card(card.copy(language = french.language))), Msg.OpenBuiltWith))
    Result.all(
      List(
        has(page, "aria-label=\"" + french.texts.builtWith.hint + "\""),
        has(page, ">" + french.texts.builtWith.name + "</h2>"),
        has(page, "aria-label=\"" + french.texts.builtWith.close + "\""),
        has(page, "aria-label=\"" + french.texts.card.picture + "\""),
        hasNot(page, texts.builtWith.hint),
      )
    )
  }

  def popUpOnlyOpen: Result = Result.all(
    List(form, waiting).flatMap { model =>
      val open = after(model, Msg.OpenBuiltWith)
      List(
        count(html(model), "<dialog") ==== 0,
        count(html(open), "<dialog id=\"" + Ids.BuiltWithDialog + "\"") ==== 1,
        count(html(after(open, Msg.BuiltWithClosed)), "<dialog") ==== 0,
      )
    }
  )

  def lists: Result = {
    val page  = BuiltWithView.popUp(after(form, Msg.OpenBuiltWith)).fold("")(_.toString)
    val links = "<a [^>]*>".r.findAllIn(page).toList
    Result.all(
      List(
        has(page, "aria-labelledby=\"" + Ids.BuiltWithTitle + "\""),
        has(page, "aria-label=\"" + texts.builtWith.close + "\""),
        // One more link goes to the source code.
        links.length ==== BuiltWith.all.length + 1,
        links.filterNot(_.contains("target=\"_blank\"")) ==== Nil,
        links.filterNot(_.contains("rel=\"noopener noreferrer\"")) ==== Nil,
      ) ++
        StackGroup.all.map(group => has(page, ">" + group.label(texts.builtWith) + "<")) ++
        BuiltWith.all.flatMap { item =>
          List(
            has(page, "href=\"" + item.link + "\""),
            has(page, ">" + item.name + "<"),
            has(page, ">" + item.host + "<"),
            has(page, ">" + item.about(texts.libraries) + "<"),
          )
        }
    )
  }

  /** The links of the pop-up as the address, the logo and the rest of the HTML in the link. */
  private def linksWithLogo(page: String): List[(String, String, String)] =
    """<a [^>]*href="([^"]*)"[^>]*><img [^>]*src="([^"]*)"[^>]*>(.*?)</a>"""
      .r
      .findAllMatchIn(page)
      .map(link => (link.group(1), link.group(2), link.group(3)))
      .toList

  def itemLogos: Result = {
    val links = linksWithLogo(BuiltWithView.popUp(after(form, Msg.OpenBuiltWith)).fold("")(_.toString))
    Result.all(BuiltWith.all.map { item =>
      links
        .collect {
          case (link, logo, words) if link === item.link => (logo, words.contains(">" + item.name + "<"))
        } ====
        List((item.logo.path, true))
    })
  }

  def sourceLink: Result = Result.all(Languages.sites.map { site =>
    val start = after(form, Msg.SiteLanguageChosen(site))
    val links = linksWithLogo(BuiltWithView.popUp(after(start, Msg.OpenBuiltWith)).fold("")(_.toString))
    links.collect {
      case (link, logo, words) if link === Site.Repository =>
        (logo, words.contains(">" + site.texts.builtWith.source + "<"))
    } ==== List((StackLogo.GitHub.path, true))
  })

  def korean: Result = SiteLanguage.parse("ko").fold(Result.failure) { site =>
    val start = after(form, Msg.SiteLanguageChosen(site))
    val page  = BuiltWithView.popUp(after(start, Msg.OpenBuiltWith)).fold("")(_.toString)
    val words = StackGroup.all.map(_.label(site.texts.builtWith)) ++ BuiltWith.all.map(_.about(site.texts.libraries))
    val old   = StackGroup.all.map(_.label(texts.builtWith)) ++ BuiltWith.all.map(_.about(texts.libraries))
    Result.all(
      List(has(html(start), ">Scala로 만들었어요<"), has(page, ">Scala로 만들었어요<"), has(page, "aria-label=\"닫기\"")) ++
        words.map(word => has(page, ">" + word + "<")) ++ old.map(word => hasNot(page, ">" + word + "<"))
    )
  }

  /** The French site has no texts about the libraries, so a screen reader must read the English ones in English. */
  def englishLibraries: Result = SiteLanguage.parse("fr").fold(Result.failure) { site =>
    val start = after(form, Msg.SiteLanguageChosen(site))
    val page  = BuiltWithView.popUp(after(start, Msg.OpenBuiltWith)).fold("")(_.toString)
    Result.all(
      StackGroup.all.map(group => has(page, ">" + group.label(site.texts.builtWith) + "<")) ++
        BuiltWith
          .all
          .map(item =>
            has(page, s"""<span class="built-with-about" lang="en" dir="ltr">${item.about(texts.libraries)}<""")
          )
    )
  }

  def clicks: Result = Result.all(
    List(
      Result.assert(PopUpView.clickIn(onDialog = true, Msg.CloseBuiltWith) == Msg.CloseBuiltWith),
      Result.assert(PopUpView.clickIn(onDialog = false, Msg.CloseBuiltWith) == Msg.NoOp),
    )
  )
}
