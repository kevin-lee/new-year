package kevinlee.newyear.model

import cats.derived.*
import cats.{Eq, Show}
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.{Greeting, Language}

/** The person who gets the card, and how the message to them starts. */
final case class Receiver(name: PersonName, greeting: Greeting) derives Eq, Show

/** A New Year card: who sends it, and who gets it. With no receiver, the card is for anyone, and it has no greeting. The
  * greeting is one of `language`, the language of the message. `year` is the new year.
  */
final case class NewYearCard(
  from: PersonName,
  to: Option[Receiver],
  language: Language,
  year: CardYear,
) derives Eq,
      Show
