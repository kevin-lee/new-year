package kevinlee.newyear.gen

import kevinlee.newyear.i18n.{Languages, SiteTexts}
import kevinlee.newyear.site.Site
import tyrian.*
import tyrian.Html.*

/** Renders `index.html` with the HTML tags of Tyrian.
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

  private def page(google: List[Html[Nothing]]): Html[Nothing] =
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
          metaProperty("og:url", Site.Url),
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

  /** The page, with the Google tag when `analytics` has IDs. */
  def render(analytics: Option[Analytics]): String =
    "<!doctype html>" + HtmlText.withoutVoidEndTags(page(analytics.toList.flatMap(googleTag)).render) + "\n"
}
