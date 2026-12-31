package kevinlee.newyear.util

import cats.Eval
import cats.syntax.all.*
import kevinlee.newyear.app.{LanguageTarget, NamedLanguage}
import kevinlee.newyear.i18n.{Language, Languages, SiteLanguage}

import scala.scalajs.js
import scala.util.Try

/** The names of the languages of a message in the language of the site. The browser knows the names, so no language file
  * has them. For the English site, and when the browser has no name, it is the English name of the language file.
  */
object LanguageNames {

  /** The function of the browser that gives the name of a language code. Without `fallback`, it gives the code back when
    * it does not know the name.
    */
  private def browserNames(site: SiteLanguage): Language => Option[String] =
    Try {
      val options = js.Dynamic.literal(`type` = "language", fallback = "none")
      js.Dynamic.newInstance(js.Dynamic.global.Intl.DisplayNames)(js.Array(site.language.code), options)
    }.fold(
      _ => _ => none[String],
      names =>
        language => Try(names.of(language.code): Any).toOption.collect { case name: String if name.nonEmpty => name },
    )

  private def namesIn(site: SiteLanguage): List[NamedLanguage] = {
    val nameOf: Language => Option[String] =
      if (site === Languages.English) _ => none[String] else browserNames(site)
    Languages.all.map(language => NamedLanguage(language, nameOf(language).getOrElse(language.englishName)))
  }

  /** The browser needs time for the names, so each list is made only when the site shows it, and only once. */
  private lazy val bySite: Map[String, Eval[List[NamedLanguage]]] =
    Languages.sites.map(site => site.language.code -> Eval.later(namesIn(site))).toMap

  /** The languages that the visitor can choose for `target`, with their names in the language of the site. */
  def of(target: LanguageTarget, site: SiteLanguage): List[NamedLanguage] = target match {
    case LanguageTarget.Message => in(site)
    case LanguageTarget.Site =>
      val codes = Languages.sites.map(_.language)
      in(site).filter(named => codes.contains_(named.language))
  }

  /** The languages of a message, in the order of the list. */
  def in(site: SiteLanguage): List[NamedLanguage] = bySite.get(site.language.code).fold(namesIn(site))(_.value)
}
