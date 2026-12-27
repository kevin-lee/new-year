package kevinlee.newyear.paint

import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.Language
import kevinlee.newyear.model.NewYearCard

/** What the drawing shows of a card. With the form, there is no card yet. */
final case class CardContent(
  language: Language,
  year: CardYear,
  card: Option[NewYearCard],
)
