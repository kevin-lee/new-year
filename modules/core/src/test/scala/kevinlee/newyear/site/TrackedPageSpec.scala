package kevinlee.newyear.site

import hedgehog.*
import hedgehog.runner.*

object TrackedPageSpec extends Properties {

  override def tests: List[Test] = List(
    example("each page has its own address for the reports", addresses),
    example("the address has no file name of the base, so that index.html gives the same reports", fileName),
    example("each page has its own title", titles),
  )

  def addresses: Result =
    TrackedPage.all.map(_.address("https://new-year.kevinly.dev/")) ==== List(
      "https://new-year.kevinly.dev/",
      "https://new-year.kevinly.dev/share",
      "https://new-year.kevinly.dev/card",
      "https://new-year.kevinly.dev/broken-link",
    )

  def fileName: Result =
    (TrackedPage.all.map(_.address("https://kevin-lee.github.io/new-year/index.html")) ====
      TrackedPage.all.map(_.address("https://kevin-lee.github.io/new-year/")))
      .and(
        TrackedPage
          .Card
          .address("https://kevin-lee.github.io/new-year/") ==== "https://kevin-lee.github.io/new-year/card"
      )

  def titles: Result =
    TrackedPage.all.map(_.title) ==== List(Site.Title, "Share the link", "A card", "A broken link")
}
