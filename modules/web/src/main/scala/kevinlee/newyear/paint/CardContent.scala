package kevinlee.newyear.paint

import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.Language
import kevinlee.newyear.message.MessageFont
import kevinlee.newyear.model.NewYearCard

/** What the drawing shows of a card. With the form, there is no card yet. `font` is the font of the calendar. */
final case class CardContent(
  language: Language,
  year: CardYear,
  card: Option[NewYearCard],
  font: MessageFont,
)

object CardContent {
  def of(language: Language, year: CardYear, card: Option[NewYearCard]): CardContent =
    CardContent(language, year, card, MessageFont.of(language))
}
