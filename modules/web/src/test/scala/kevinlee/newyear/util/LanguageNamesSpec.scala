package kevinlee.newyear.util

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.i18n.{Languages, SiteLanguage}

/** Tests of the names from `Intl.DisplayNames`, which Node.js has too. */
object LanguageNamesSpec extends Properties {

  override def tests: List[Test] = List(
    example("the English site has the English names of the language files", english),
    example("each language of the site has a name for each language", everySite),
    example("the Korean site has a Korean name for each language", korean),
  )

  def english: Result = LanguageNames.in(Languages.English).map(named => (named.language.code, named.siteName)) ====
    Languages.all.map(language => (language.code, language.englishName))

  def everySite: Result = Languages
    .sites
    .filter(site => LanguageNames.in(site).map(_.siteName).filter(_.nonEmpty).length =!= Languages.all.length)
    .map(_.language.code) ==== Nil

  def korean: Result = SiteLanguage.parse("ko").fold(Result.failure) { site =>
    val names = LanguageNames.in(site)
    Result.all(
      List(
        names.map(_.language) ==== Languages.all,
        names.filterNot(_.siteName.exists(letter => letter >= '가' && letter <= '힣')) ==== Nil,
        names.find(_.language.code === "en").map(_.siteName) ==== "영어".some,
      )
    )
  }
}
