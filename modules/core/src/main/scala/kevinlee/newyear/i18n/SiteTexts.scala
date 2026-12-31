package kevinlee.newyear.i18n

import cats.syntax.all.*
import cats.{Eq, Show}

/** The texts of the site in one language. The names are the names in the files in the folder `i18n`. */
final case class SiteTexts(
  page: SiteTexts.Page,
  form: SiteTexts.Form,
  link: SiteTexts.Link,
  card: SiteTexts.Card,
  builtWith: SiteTexts.BuiltWith,
  libraries: SiteTexts.Libraries,
)

object SiteTexts {

  final case class Page(
    loadingTitle: String,
    loadingNote: String,
    language: String,
  )

  /** `fromHintAsTyped` is in the place of `fromHint` when the card adds no words to the name of the sender, see
    * `Language.showsSenderAsTyped`. `fromHintExample` is in its place when the message is in the language of the site, because
    * the example is in this language. A language whose card adds words has no example, because the card adds the closing.
    */
  final case class Form(
    title: String,
    lead: String,
    brokenLink: String,
    from: String,
    fromHint: String,
    fromHintAsTyped: String,
    fromHintExample: Option[String],
    fromMissing: String,
    to: String,
    toHint: String,
    toMissing: String,
    withoutName: String,
    messageLanguage: String,
    searchLanguage: String,
    noLanguage: String,
    greeting: String,
    submit: String,
  )

  /** `leadWithoutQrCode` is in the place of `lead` when the link is too long for a QR code. `previewOnly` names the apps that the second link is for, and `previewNote` tells who gets the names in it. A screen reader hears `copiedStatus` after a copy, and `selectedStatus` after the browser refused it. */
  final case class Link(
    ready: Template,
    readyForAnyone: String,
    lead: String,
    leadWithoutQrCode: String,
    qrCode: String,
    address: String,
    copy: String,
    copied: String,
    selected: String,
    copiedStatus: String,
    selectedStatus: String,
    saveQrCode: String,
    share: String,
    shareTitle: Template,
    shareTitleForAnyone: String,
    visit: String,
    changeNames: String,
    previewOnly: String,
    previewNote: String,
  )

  /** `picture` tells a screen reader what the animation shows. Only the sender sees `backToLink`. The other buttons are in the
    * language of the card, see [[ButtonsTexts]].
    */
  final case class Card(
    tabTitle: Template,
    tabTitleForAnyone: String,
    heading: Template,
    headingForAnyone: String,
    picture: String,
    backToLink: String,
  )

  /** The badge and the pop-up with the libraries, and the names of their groups. */
  final case class BuiltWith(
    name: String,
    hint: String,
    intro: String,
    source: String,
    close: String,
    languages: String,
    scalaLibraries: String,
    tests: String,
    buildTools: String,
    webLibraries: String,
    sounds: String,
  )

  /** What the site uses each library, tool or font for. See `BuiltWith` in the package `site`. */
  final case class Libraries(
    scala3: String,
    scalaJs: String,
    tyrian: String,
    cats: String,
    catsEffect: String,
    kittens: String,
    circe: String,
    refined4s: String,
    scalaJsDom: String,
    hedgehog: String,
    sbt: String,
    sbtCrossproject: String,
    sbtDevoops: String,
    sbtGithubPages: String,
    scalafmt: String,
    scalafix: String,
    vite: String,
    vitePluginScalajs: String,
    qrcodeGenerator: String,
    gochiHand: String,
    gaegu: String,
    playpenSans: String,
    notoSerif: String,
    kleeOne: String,
    wenkai: String,
    padauk: String,
    kavivanar: String,
    lakkiReddy: String,
    chilanka: String,
    bodoniModa: String,
    notoSerifKr: String,
    backgroundMusic: String,
    fireworksSound: String,
    koreanBellSound: String,
    bigBenSound: String,
    paperSound: String,
  )

  extension (texts: SiteTexts) {

    /** The texts in the hand-written font: the titles, the hints in the inputs and the loading screen. */
    def handWritten: List[String] = List(
      texts.page.loadingTitle,
      texts.page.loadingNote,
      texts.form.title,
      texts.form.fromHint,
      texts.form.fromHintAsTyped,
      texts.form.toHint,
      texts.form.messageLanguage,
      texts.link.ready.value,
      texts.link.readyForAnyone,
      texts.card.backToLink,
      texts.builtWith.name,
    ) ++ texts.form.fromHintExample.toList
  }
}

/** A language that the site itself can use, and not only a message. `librariesLanguage` is the language of `texts.libraries`. It is
  * English when the language has no texts about the libraries.
  */
final case class SiteLanguage(language: Language, texts: SiteTexts, librariesLanguage: Language)

object SiteLanguage {

  given siteLanguageEq: Eq[SiteLanguage] = Eq.by(_.language)

  given siteLanguageShow: Show[SiteLanguage] = Show.show(_.language.show)

  def parse(code: String): Option[SiteLanguage] = Languages.sites.find(_.language.code === code)

  /** The first parts of other codes that a browser can have for a language: old codes, and Norwegian. The site has only Bokmål, and
    * everybody who writes Nynorsk reads it.
    */
  private val OtherNames: Map[String, String] =
    Map("no" -> "nb", "nn" -> "nb", "tl" -> "fil", "iw" -> "he", "in" -> "id")

  /** The parts that a code means but does not have. In these regions, people write the language in another script. */
  private def scriptOf(parts: List[String]): List[String] = parts match {
    case "pa" :: more if more.contains("pk") => List("arab")
    case "zh" :: more if more.contains("mo") => List("hant", "hk")
    case _ => Nil
  }

  private def parts(code: String): List[String] = {
    val found = code.toLowerCase.split('-').toList
    found.headOption.toList.map(first => OtherNames.getOrElse(first, first)) ++ found.drop(1) ++ scriptOf(found)
  }

  /** The language of `languages` with the same first part as `wanted` and the most other parts in common. So `zh-TW` gets
    * `zh-Hant-TW` before `zh-Hans`.
    */
  private[i18n] def closest(languages: List[String], wanted: String): Option[String] = {
    val wantedParts = parts(wanted)
    languages
      .filter(code => parts(code).headOption === wantedParts.headOption)
      .maxByOption(code => parts(code).intersect(wantedParts).length)
  }

  /** The language for a visitor: the one that they chose, or the first language of their browser that the site has, or
    * English.
    */
  def choose(stored: Option[String], browser: List[String]): SiteLanguage =
    stored
      .flatMap(parse)
      .orElse(browser.collectFirstSome(closest(Languages.sites.map(_.language.code), _)).flatMap(parse))
      .getOrElse(Languages.English)
}
