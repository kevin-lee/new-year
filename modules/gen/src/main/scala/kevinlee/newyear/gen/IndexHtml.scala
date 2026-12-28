package kevinlee.newyear.gen

import kevinlee.newyear.i18n.{Languages, SiteTexts}
import kevinlee.newyear.model.Route
import kevinlee.newyear.site.Site
import tyrian.*
import tyrian.Html.*

/** Renders `index.html` and `card.html` with the HTML tags of Tyrian.
  *
  * The JVM renderer of Tyrian does not escape text or attribute values, so each value goes through
  * [[HtmlText.escape]]. It also writes an end tag for void elements, which [[HtmlText.withoutVoidEndTags]] removes.
  * Vite changes the addresses that start with `/` to the base of the site.
  */
object IndexHtml {

  val Description: String =
    "Send a Happy New Year card with a link. It flies from Sydney to Seoul and London, and ends with the first sunrise."

  /** What a message app shows for a shared link. */
  val SocialTitle: String       = "A New Year card is here for you"
  val SocialDescription: String = "Tap the rocket and fly from Sydney to Seoul and London, to the first sunrise."

  /** The picture that a message app shows for a shared link. It is the same for each link, because the page is
    * the same file for each card. `path` is its place in `static/public`, and also on the site.
    */
  object SocialPicture {
    val path: String     = "assets/link-preview.jpg"
    val mimeType: String = "image/jpeg"
    val width: Int       = 1200
    val height: Int      = 630
    val alt: String      =
      "Paper cut fireworks over the Sydney Opera House and the Harbour Bridge, with the words Happy New Year"
  }

  /** The page is the same file for each visitor, so its texts are in English. The application changes them later. */
  private val texts: SiteTexts = Languages.English.texts

  private def escaped(value: String): Elem[Nothing] = text(HtmlText.escape(value))

  private def metaName(key: String, value: String): Html[Nothing] =
    meta(name := key, content := HtmlText.escape(value))

  private def metaProperty(key: String, value: String): Html[Nothing] =
    meta(attribute("property", key), content := HtmlText.escape(value))

  /** The Google tag: the library, loaded with `async`, and the script that configures each ID. The config is before
    * the script of the app, so that `gtag` exists when the app sends the first page view.
    */
  private def googleTag(analytics: Analytics): List[Html[Nothing]] =
    List(
      script(attribute("async", ""), src := HtmlText.escape(analytics.loaderSrc))(),
      raw("script")(analytics.configScript),
    )

  /** The loading screen: a spark that glows. It shows until the application hides it. */
  private def loading: Html[Nothing] =
    div(id := Site.LoadingId, cls := "wait", attribute("role", "status"))(
      div(cls := "wait-spark", attribute("aria-hidden", "true"))(),
      p(id := Site.LoadingTitleId, cls := "wait-title")(escaped(texts.page.loadingTitle)),
      p(id := Site.LoadingNoteId, cls := "wait-note")(escaped(texts.page.loadingNote)),
    )

  /** Moves the query of the address after `#` when `condition` is true, because the query can have the names. The Google
    * tag sends its own first page view and other events with the address and the query, so this must run before that tag
    * loads. `Route.parse` reads the moved query.
    *
    * It does not hide the names from the Google tag. The tag can read the part after `#` too, and sends it when an event
    * has a full address, for example the address of a form or of a link. So no form and no link of the site may have
    * the address of a card.
    */
  private def moveQueryWhen(condition: String): String =
    s"""if ($condition) {
       |  const hash = location.hash.startsWith("#/") ? location.hash : "#" + location.search;
       |  history.replaceState(null, "", location.pathname + hash);
       |}""".stripMargin

  /** The regular expression for a query with a card. An app can change `&` to `&amp;`, so `;` can be before the name. */
  val CardQuery: String = s"[?&;]${Route.CardParameter}="

  /** The script of the first page. The site makes no link to the first page with a card in the query, but such a link
    * opens the card. Other queries stay, because Google Analytics reads `utm_source` and similar parameters.
    */
  val FirstPageScript: String = moveQueryWhen(s"/$CardQuery/.test(location.search)")

  /** The script of the page of a card. An app that makes a preview does not run it, so it does not change the preview.
    *
    * First, it moves each query. Then it asks search engines not to list the card, because its address and its title can
    * have names.
    */
  val CardScript: String =
    s"""${moveQueryWhen("location.search")}
       |const robots = document.createElement("meta");
       |robots.name = "robots";
       |robots.content = "noindex";
       |document.head.append(robots);""".stripMargin

  /** `own` is what the first page and the page of a card do not have in common. */
  private def page(own: List[Html[Nothing]], google: List[Html[Nothing]]): Html[Nothing] =
    html(lang := Languages.English.language.code)(
      head(
        List(
          meta(charset := "UTF-8"),
          metaName("viewport", "width=device-width, initial-scale=1.0, viewport-fit=cover"),
          title(escaped(texts.form.title)),
          metaName("description", Description),
          metaName("theme-color", "#0b1030"),
          metaProperty("og:title", SocialTitle),
          metaProperty("og:description", SocialDescription),
          metaProperty("og:type", "website"),
        ) ++ own ++ List(
          metaProperty("og:image", Site.Url + SocialPicture.path),
          metaProperty("og:image:type", SocialPicture.mimeType),
          metaProperty("og:image:width", SocialPicture.width.toString),
          metaProperty("og:image:height", SocialPicture.height.toString),
          metaProperty("og:image:alt", SocialPicture.alt),
          // Without it, X shows only a small picture next to the text.
          metaName("twitter:card", "summary_large_image"),
        ) ++ google ++ List(
          link(rel := "icon", href := "/favicon.svg", tpe := "image/svg+xml"),
          link(rel := "stylesheet", href := "/static/styles/main.css"),
        )
      ),
      body(
        div(id := "app")(),
        loading,
        script(tpe := "module", src := "/main.js")(),
      ),
    )

  private def textOf(html: Html[Nothing]): String =
    "<!doctype html>" + HtmlText.withoutVoidEndTags(html.render) + "\n"

  /** The first page, with the Google tag when `analytics` has IDs. */
  def render(analytics: Option[Analytics]): String =
    textOf(
      page(
        List(metaProperty("og:url", Site.Url), raw("script")(FirstPageScript)),
        analytics.toList.flatMap(googleTag),
      )
    )

  /** The page that the links of `CardAddress.InQuery` open. It has no `og:url`: the page is the same file for each card, so
    * the tag could only have the address of 1 page, and the preview of each card would open that page. No other site gets
    * the query of its address.
    */
  def renderCard(analytics: Option[Analytics]): String =
    textOf(
      page(
        List(metaName("referrer", "strict-origin"), raw("script")(CardScript)),
        analytics.toList.flatMap(googleTag),
      )
    )
}
