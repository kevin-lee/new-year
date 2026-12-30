package kevinlee.newyear.message

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.newyear.NewYearGens
import kevinlee.newyear.card.CardYear
import kevinlee.newyear.i18n.{Language, Languages}
import kevinlee.newyear.model.{NewYearCard, PersonName, Receiver}

object MessageLayoutSpec extends Properties {

  override def tests: List[Test] = List(
    example("the English message is the approved one", english),
    example("the Korean message is the approved one", korean),
    example("a wide and a tall picture have the same words", sameWords),
    example("a card with no name has no greeting", noName),
    property("no line is wider than its share of the picture, also with long names in any script", inside),
    property("each letter has its own place in the order of reading", order),
    property("the message fits above the sea", height),
    example("a name from right to left keeps its order", rightToLeft),
    example("a Korean line that fits has wide spaces and letters of the full size", wideSpaces),
    example("an English line that fits has normal spaces and letters of the full size", normalSpaces),
    example("a Korean line with many spaces that is too long fills its share of the picture", manySpaces),
    example("a line that is too long fills its share also when its letters are narrower together", narrowTogether),
  )

  /** A font whose letters are all half as wide as they are high. */
  private def measure(text: String, size: Double): Double = text.length.toDouble * size * 0.5

  private def cardOf(language: Language, from: String, to: Option[String]): NewYearCard = NewYearCard(
    PersonName.unsafeFrom(from),
    to.map(name => Receiver(PersonName.unsafeFrom(name), language.defaultGreeting)),
    language,
    CardYear.Year2027,
  )

  private def linesOf(card: NewYearCard, shape: CardShape): List[String] =
    MessageLayout.linesOf(card, shape).map(_.text)

  def english: Result = MessageLayout.textOf(cardOf(Languages.English.language, "Noah", "Emma".some)) ====
    List(
      "Dear Emma,",
      "Happy New Year!",
      "May a healthy today lead to a happy tomorrow, and may every new day of the coming year be filled with warm hope.",
      "From Noah",
    )

  def korean: Result = Language.parse("ko").fold(Result.failure) { language =>
    MessageLayout.textOf(cardOf(language, "Noah", "Emma".some)) ====
      List(
        "Emma에게,",
        "새해 복 많이 받으세요!",
        "건강한 오늘이 행복한 내일로 이어지고, 맞이하는 모든 날이 따뜻한 희망으로 채워지는 한 해가 되기를 바랍니다.",
        "Noah 드림",
      )
  }

  def sameWords: Result = Result.all(Languages.all.map { language =>
    val card = cardOf(language, "Noah", "Emma".some)
    linesOf(card, CardShape.Wide).mkString(" ") ==== linesOf(card, CardShape.Tall).mkString(" ")
  })

  def noName: Result =
    MessageLayout.linesOf(cardOf(Languages.English.language, "Noah", none), CardShape.Wide).map(_.role).distinct ====
      List(LineRole.NewYear, LineRole.Wish, LineRole.Signature)

  private val genSize: Gen[(Double, Double)] =
    Gen.elementUnsafe(List((1280.0, 720.0), (390.0, 844.0), (320.0, 568.0), (844.0, 390.0), (1024.0, 1366.0)))

  def inside: Property =
    for {
      card <- NewYearGens.genCard.forAll
      size <- genSize.forAll
      (width, height) = size
      layout          = MessageLayout.of(card, width, height)(measure)
      // The numbers are not exact, so the limit is a tiny bit larger.
      limit           = width * MessageLayout.WidthShare / 2.0 + 1.0e-6
    } yield Result.assert(
      layout.letters.nonEmpty &&
        layout.letters.forall(letter => math.abs(letter.x) + measure(letter.text, letter.size) / 2.0 <= limit)
    )

  def order: Property =
    for {
      card <- NewYearGens.genCard.forAll
      layout = MessageLayout.of(card, 1280.0, 720.0)(measure)
    } yield layout.letters.map(_.index).sorted ==== layout.letters.indices.toList

  def height: Property =
    for {
      card <- NewYearGens.genCard.forAll
      size <- genSize.forAll
      (width, height) = size
      layout          = MessageLayout.of(card, width, height)(measure)
    } yield Result.assert(layout.height <= height * 0.7).log(s"${layout.height} of $height")

  def rightToLeft: Result = {
    val layout  = MessageLayout.of(cardOf(Languages.English.language, "Noah", "דנה".some), 1280.0, 720.0)(measure)
    val letters = layout.letters.filter(_.role === LineRole.Greeting)
    Result.all(
      List(
        letters.sortBy(_.index).map(_.text).mkString ==== "Dearדנה,",
        letters.sortBy(_.x).map(_.text).mkString ==== "Dearהנד,",
      )
    )
  }

  /** The size of the greeting, and the distance between the middles of its first 2 letters, which have a space between them. */
  private def firstGap(card: NewYearCard): Option[(Double, Double)] =
    MessageLayout.of(card, 1280.0, 720.0)(measure).letters.filter(_.role === LineRole.Greeting).sortBy(_.index) match {
      case one :: other :: _ => (one.size, other.x - one.x).some
      case _ => none[(Double, Double)]
    }

  private def hasGap(card: NewYearCard, space: Double): Result =
    firstGap(card).fold(Result.failure) {
      case (size, gap) =>
        // The height of the picture limits the letters here: 720 * 0.145 * 0.42.
        val full = 720.0 * 0.145 * 0.42
        // Half of each letter and the space. Each of the 3 is half as wide as it is high.
        Result
          .assert(math.abs(size - full) < 1.0e-9 && math.abs(gap - full * 0.5 * (1.0 + space)) < 1.0e-9)
          .log(s"size $size, gap $gap")
    }

  def wideSpaces: Result = Language.parse("ko").fold(Result.failure) { language =>
    hasGap(cardOf(language, "Noah", "가 나".some), 1.4)
  }

  def normalSpaces: Result = {
    val english = Languages.English.language
    val card    = cardOf(english, "Noah", "Emma".some)
    english.message.greetings.toList.find(_.text.fill("i").startsWith("i")).fold(Result.failure) { nameFirst =>
      hasGap(card.copy(to = Receiver(PersonName.unsafeFrom("i j"), nameFirst).some), 1.0)
    }
  }

  /** The greeting of a card on a phone goes from one end of its share of the width to the other. */
  private def fillsShare(card: NewYearCard)(measure: (String, Double) => Double): Result = {
    val width   = 390.0
    val letters = MessageLayout.of(card, width, 844.0)(measure).letters.filter(_.role === LineRole.Greeting)
    val lefts   = letters.map(letter => letter.x - measure(letter.text, letter.size) / 2.0)
    val rights  = letters.map(letter => letter.x + measure(letter.text, letter.size) / 2.0)
    val share   = rights.maxOption.getOrElse(0.0) - lefts.minOption.getOrElse(0.0)
    Result
      .assert(math.abs(share / width - MessageLayout.WidthShare) < 1.0e-9)
      .log(s"${card.to.map(_.name.value)} has ${share / width} of the width")
  }

  def manySpaces: Result = Language.parse("ko").fold(Result.failure) { language =>
    Result.all(
      List("사랑하는 우리 할머니 그리고 할아버지", List.fill(19)("가").mkString(" "), List.fill(20)("i").mkString(" "))
        .map(name => fillsShare(cardOf(language, "Noah", name.some))(measure))
    )
  }

  /** In some fonts, 2 letters are closer together than their widths say. The card draws each letter alone. */
  def narrowTogether: Result =
    fillsShare(cardOf(Languages.English.language, "Noah", List.fill(10)("AVA").mkString(" ").some)) { (text, size) =>
      measure(text, size) * (if (text.length > 1) 0.9 else 1.0)
    }
}
