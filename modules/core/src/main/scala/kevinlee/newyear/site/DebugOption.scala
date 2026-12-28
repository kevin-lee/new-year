package kevinlee.newyear.site

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}

/** What a developer can ask for in the query of the address, for example `https://new-year.kevinly.dev/?debug=text#/2027/...`.
  * The query is before the `#`. The links that people share have no query, so they never have a debug option.
  */
enum DebugOption(val value: String) derives Eq, Show {

  /** The site behaves as in a browser that cannot draw the animation, so a card shows as a letter. */
  case Text extends DebugOption("text")
}

object DebugOption {

  private val Name: String = "debug"

  /** The option in a query such as `?debug=text`. */
  def parse(query: String): Option[DebugOption] = {
    val parts = query.stripPrefix("?").split('&').toList
    DebugOption.values.toList.find(option => parts.contains_(Name + "=" + option.value))
  }
}
