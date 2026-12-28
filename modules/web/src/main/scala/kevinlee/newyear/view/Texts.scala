package kevinlee.newyear.view

import kevinlee.newyear.i18n.{SiteTexts, Template}
import kevinlee.newyear.model.NewYearCard

/** The texts of the site that have the name of the receiver, when there is one. */
object Texts {

  private def withReceiver(card: NewYearCard, named: Template, anyone: String): String =
    card.to.fold(anyone)(to => named.fill(to.name.value))

  /** The title of the browser tab of a card. */
  def tabTitleFor(texts: SiteTexts, card: NewYearCard): String =
    withReceiver(card, texts.card.tabTitle, texts.card.tabTitleForAnyone)

  /** The heading of a card for a screen reader, with the animation and with the letter. */
  def headingFor(texts: SiteTexts, card: NewYearCard): String =
    withReceiver(card, texts.card.heading, texts.card.headingForAnyone)

  /** The title of the link in the share sheet of the device. */
  def shareTitleFor(texts: SiteTexts, card: NewYearCard): String =
    withReceiver(card, texts.link.shareTitle, texts.link.shareTitleForAnyone)

  /** The title of the page with the link. The sender reads it. */
  def readyFor(texts: SiteTexts, card: NewYearCard): String =
    withReceiver(card, texts.link.ready, texts.link.readyForAnyone)
}
