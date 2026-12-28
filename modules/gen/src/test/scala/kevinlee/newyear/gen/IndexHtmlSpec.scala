package kevinlee.newyear.gen

import cats.data.NonEmptyList
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

import java.io.ByteArrayInputStream
import java.nio.file.{Files, Path, Paths}
import javax.imageio.ImageIO

object IndexHtmlSpec extends Properties {

  override def tests: List[Test] = List(
    example("the page has the place of the app, and the loading screen after it", wholePage),
    example("the page of a card is the first page with no address of its own, and asks not to be listed", cardPage),
    example("each page moves the query with a card after # before the Google tag loads", movedQuery),
    example("the first page moves only a query with a card", cardQueries),
    example("the picture of a shared link is in the published files, with the type and the size in the tags", picture),
    example("with no analytics, the page has no Google tag", noAnalytics),
    example("with analytics, the head has the Google tag before the app starts", withAnalytics),
    example("escape changes the characters that have a meaning in HTML", escapes),
  )

  def wholePage: Result =
    IndexHtml.render(none[Analytics]) ==== List(
      """<!doctype html><html lang="en"><head>""",
      """<meta charset="UTF-8">""",
      """<meta name="viewport" content="width=device-width, initial-scale=1.0, viewport-fit=cover">""",
      """<title>Send a New Year card</title>""",
      """<meta name="description" content="Send a Happy New Year card with a link. It flies from Sydney to Seoul and London, and ends with the first sunrise.">""",
      """<meta name="theme-color" content="#0b1030">""",
      """<meta property="og:title" content="A New Year card is here for you">""",
      """<meta property="og:description" content="Tap the rocket and fly from Sydney to Seoul and London, to the first sunrise.">""",
      """<meta property="og:type" content="website">""",
      """<meta property="og:url" content="https://new-year.kevinly.dev/">""",
      s"<script>${IndexHtml.FirstPageScript}</script>",
      """<meta property="og:image" content="https://new-year.kevinly.dev/assets/link-preview.jpg">""",
      """<meta property="og:image:type" content="image/jpeg">""",
      """<meta property="og:image:width" content="1200">""",
      """<meta property="og:image:height" content="630">""",
      """<meta property="og:image:alt" content="Paper cut fireworks over the Sydney Opera House and the Harbour Bridge, with the words Happy New Year">""",
      """<meta name="twitter:card" content="summary_large_image">""",
      """<link rel="icon" href="/favicon.svg" type="image/svg+xml">""",
      """<link rel="stylesheet" href="/static/styles/main.css">""",
      """</head><body>""",
      """<div id="app"></div>""",
      """<div id="loading" class="wait" role="status">""",
      """<div class="wait-spark" aria-hidden="true"></div>""",
      """<p id="loading-title" class="wait-title">Please wait</p>""",
      """<p id="loading-note" class="wait-note">The rocket is getting ready…</p>""",
      "</div>",
      """<script type="module" src="/main.js"></script>""",
      "</body></html>\n",
    ).mkString

  def cardPage: Result = {
    val first =
      """<meta property="og:url" content="https://new-year.kevinly.dev/">""" +
        s"<script>${IndexHtml.FirstPageScript}</script>"
    val own   = """<meta name="referrer" content="strict-origin">""" + s"<script>${IndexHtml.CardScript}</script>"
    val html  = IndexHtml.renderCard(none[Analytics])
    Result.all(
      List(
        html ==== IndexHtml.render(none[Analytics]).replace(first, own),
        Result.assert(!html.contains("og:url")).log(html),
        Result.assert(IndexHtml.CardScript.contains("noindex")).log(IndexHtml.CardScript),
      )
    )
  }

  def movedQuery: Result = {
    val analytics = Analytics(NonEmptyList.of(Analytics.MeasurementId("G-ABC123"))).some
    Result.all(
      List(IndexHtml.render(analytics), IndexHtml.renderCard(analytics)).map { html =>
        val moved = html.indexOf("history.replaceState")
        Result.assert(moved > 0 && moved < html.indexOf("googletagmanager")).log(html)
      }
    )
  }

  def cardQueries: Result = {
    val pattern                         = IndexHtml.CardQuery.r
    def hasCard(query: String): Boolean = pattern.findFirstIn(query).isDefined
    Result.all(
      Result.assert(IndexHtml.FirstPageScript.contains(s"/${IndexHtml.CardQuery}/.test(location.search)")) ::
        List("?m=abc", "?fbclid=x&m=abc", "?fbclid=x&amp;m=abc").map(query =>
          Result.assert(hasCard(query)).log(query)
        ) ++
        // Google Analytics and the developers need these.
        List("", "?utm_source=x&utm_medium=y", "?utm_medium=m", "?debug=text").map(query =>
          Result.assert(!hasCard(query)).log(query)
        )
    )
  }

  /** The folder that Vite copies to the site. The tests run in the root folder of the repository. */
  private val published: Path = Paths.get("static", "public")

  /** A message app loads the picture before it shows the preview, so the file stays small. */
  private val MaxPictureBytes: Int = 300 * 1024

  def picture: Result = {
    val bytes  = Files.readAllBytes(published.resolve(IndexHtml.SocialPicture.path))
    val reader = ImageIO.getImageReadersByMIMEType(IndexHtml.SocialPicture.mimeType).next()
    reader.setInput(ImageIO.createImageInputStream(new ByteArrayInputStream(bytes)))
    Result.all(
      List(
        reader.getWidth(0) ==== IndexHtml.SocialPicture.width,
        reader.getHeight(0) ==== IndexHtml.SocialPicture.height,
        Result.assert(bytes.length <= MaxPictureBytes).log(s"${bytes.length} bytes"),
      )
    )
  }

  def noAnalytics: Result = {
    val html = IndexHtml.render(none[Analytics])
    Result.all(
      List("googletagmanager", "gtag(", "dataLayer").map(part => Result.assert(!html.contains(part)).log(part))
    )
  }

  def withAnalytics: Result = {
    val analytics = Analytics(NonEmptyList.of(Analytics.MeasurementId("G-ABC123"), Analytics.MeasurementId("G-XYZ789")))
    val html      = IndexHtml.render(analytics.some)
    val tag       =
      """<script async="" src="https://www.googletagmanager.com/gtag/js?id=G-ABC123"></script>""" +
        s"<script>${analytics.configScript}</script>"
    Result.all(
      List(
        Result.assert(html.contains(tag)).log(html),
        Result.assert(html.indexOf(tag) < html.indexOf("</head>")).log("the tag is in the head"),
        // Nothing else of the page changes.
        html.replace(tag, "") ==== IndexHtml.render(none[Analytics]),
      )
    )
  }

  def escapes: Result = HtmlText.escape("""<a href="x">'&'</a>""") ====
    "&lt;a href=&quot;x&quot;&gt;&#39;&amp;&#39;&lt;/a&gt;"
}
