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
    example("a card shows the sender exactly as typed when the right words depend on the receiver", senderAsTyped),
    example("a wide and a tall picture have the same words", sameWords),
    example("a text of a language with no spaces between the words has the pieces of the lines for a phone", pieces),
    property("the text for a screen reader has the same words as the picture", sameText),
    example("a card with no name has no greeting", noName),
    example("the lines of the English and the Korean message have the approved places and sizes", approvedLines),
    property("no line is wider than its share of the picture, also with long names in any script", inside),
    property("each letter has its own place in the order of reading", order),
    property("the message fits above the sea", height),
    example("the message of each language fits above the sea in each picture", eachLanguageFits),
    example("a name from right to left keeps its order", rightToLeft),
    example("a Korean line that fits has wide spaces and letters of the full size", wideSpaces),
    example("an English line that fits has normal spaces and letters of the full size", normalSpaces),
    example("a Korean line with many spaces that is too long fills its share of the picture", manySpaces),
    example("a line that is too long fills its share also when its letters are narrower together", narrowTogether),
    property("the lines of the same kind have letters of the same size", sameSize),
    property("the letters of a line do not touch the letters above them, also in a script with high letters", noTouch),
    example("a short name that is only above or below a space does not touch a letter", noTouchAtSpace),
    example("a short name between 2 words does not go down beside their letters", nameBesideLetter),
    example("2 lines with no name can have letters beside each other", besideWithNoName),
    property("the lines of a wish have the same distance", sameDistance),
    example("high letters make the message smaller and not higher, when there is no more place", keepsHeight),
    example("a high letter with nothing above it does not move its line", freePlace),
  )

  /** The box of a text in a font whose letters are all half as wide as they are high. A space has no height. */
  private def boxOf(above: Double, below: Double)(text: String, size: Double): TextBox =
    if (text === " ") TextBox(size * 0.5, 0.0, 0.0)
    else TextBox(text.length.toDouble * size * 0.5, size * above, size * below)

  /** The letters are about as high as the English ones. */
  private def measure(text: String, size: Double): TextBox = boxOf(0.62, 0.22)(text, size)

  /** The letters are as high as the ones of Hindi. */
  private def measureHigh(text: String, size: Double): TextBox = boxOf(1.23, 0.39)(text, size)

  private def widthOf(letter: PlacedLetter): Double = measure(letter.text, letter.size).width

  private def cardOf(language: Language, from: String, to: Option[String]): NewYearCard = NewYearCard(
    PersonName.unsafeFrom(from),
    to.map(name => Receiver(PersonName.unsafeFrom(name), language.defaultGreeting)),
    language,
    CardYear.Year2027,
  )

  private def linesOf(card: NewYearCard, shape: CardShape): List[String] =
    MessageLayout.linesOf(card, shape).map(_.text)

  def english: Result = MessageLayout.textOf(cardOf(Languages.English.language, "From Noah", "Emma".some)) ====
    List(
      "Dear Emma,",
      "Happy New Year!",
      "May a healthy today lead to a happy tomorrow, and may every new day of the coming year be filled with warm hope.",
      "From Noah",
    )

  def korean: Result = Language.parse("ko").fold(Result.failure) { language =>
    MessageLayout.textOf(cardOf(language, "Noah 드림", "Emma".some)) ====
      List(
        "Emma에게,",
        "새해 복 많이 받으세요!",
        "건강한 오늘이 행복한 내일로 이어지고, 맞이하는 모든 날이 따뜻한 희망으로 채워지는 한 해가 되기를 바랍니다.",
        "Noah 드림",
      )
  }

  /** The right words after the name depend on the receiver, for example `가` for a friend, so the sender types them. */
  def senderAsTyped: Result = Result.all(
    List(
      "ko"         -> List("민준", "민준 드림", "민준이가", "민준 올림"),
      "ja"         -> List("健太", "健太より", "健太 拝"),
      "en"         -> List("Noah", "From Noah", "Love, Noah"),
      "zh-Hant-TW" -> List("志明", "志明 敬上"),
      "ar"         -> List("نوح", "مع حبي، نوح"),
    ).flatMap {
      case (code, names) =>
        names.map { name =>
          val card = Language.parse(code).map(cardOf(_, name, "Emma".some))
          Result.all(
            List(
              card.flatMap(MessageLayout.textOf(_).lastOption) ==== name.some,
              card.flatMap(linesOf(_, CardShape.Wide).lastOption) ==== name.some,
              card.flatMap(linesOf(_, CardShape.Tall).lastOption) ==== name.some,
            )
          )
        }
    }
  )

  /** In some languages, a new line is not in the place of a space, so this compares only the letters. */
  def sameWords: Result = Result.all(Languages.all.map { language =>
    val card                                = cardOf(language, "Noah", "Emma".some)
    def lettersOf(shape: CardShape): String = linesOf(card, shape).mkString.filterNot(_ === ' ')
    lettersOf(CardShape.Wide) ==== lettersOf(CardShape.Tall)
  })

  /** The pieces of each text of a card, for a page with no picture. */
  private def piecesOf(code: String): Option[List[(LineRole, List[String])]] =
    Language.parse(code).map(language => MessageLayout.partsOf(cardOf(language, "Noah", "Emma".some)))

  def pieces: Result = {
    val whole =
      List("en", "ko", "ar").map(code => code -> piecesOf(code).map(_.map { case (_, texts) => texts.length }))
    Result.all(
      List(
        piecesOf("ja") ==== Some(
          List(
            LineRole.Greeting  -> List("Emmaさんへ"),
            LineRole.NewYear   -> List("あけまして", "おめでとう", "ございます"),
            LineRole.Wish      -> List("健やかな今日が", "幸せな明日につながり、", "新しい年の一日一日が", "あたたかな希望に", "満ちますように。"),
            LineRole.Signature -> List("Noah"),
          )
        ),
        whole ==== List("en", "ko", "ar").map(_ -> Some(List(1, 1, 1, 1))),
      )
    )
  }

  /** The words of a text, with 1 space between the lines. A language with no spaces between the words has none there. */
  def sameText: Property =
    for {
      language <- Gen.elementUnsafe(Languages.all).forAll
    } yield {
      val card  = cardOf(language, "Noah", "Emma".some)
      val texts = language.message
      Result.all(
        List(
          MessageLayout.textOf(card) ==== List(
            language.defaultGreeting.text.fill("Emma"),
            texts.newYear.plain,
            texts.wish.plain,
            texts.signature.fill("Noah"),
          ),
          MessageLayout.partsOf(card).map { case (role, _) => role } ==== LineRole.values.toList,
        )
      )
    }

  def noName: Result =
    MessageLayout.linesOf(cardOf(Languages.English.language, "Noah", none), CardShape.Wide).map(_.role).distinct ====
      List(LineRole.NewYear, LineRole.Wish, LineRole.Signature)

  /** The base line and the size of the letters of each line, in parts of the largest letters. */
  private def linesIn(language: Language, width: Double, height: Double, unit: Double): List[(Double, Double)] = {
    def rounded(x: Double): Double = math.rint(x / unit * 1000.0) / 1000.0
    MessageLayout
      .of(cardOf(language, "Noah", "Emma".some), width, height)(measure)
      .letters
      .map(letter => (rounded(letter.y), rounded(letter.size)))
      .distinct
  }

  def approvedLines: Result = Language.parse("ko").fold(Result.failure) { korean =>
    val wide = List((0.5, 0.42), (1.42, 1.0), (2.04, 0.4), (2.47, 0.4), (2.9, 0.4), (3.5, 0.38))
    val tall = List((0.5, 0.42), (1.42, 1.0), (2.34, 1.0)) ++
      List((2.96, 0.37), (3.39, 0.37), (3.82, 0.37), (4.25, 0.37), (4.68, 0.37), (5.28, 0.38))
    Result.all(
      List(Languages.English.language, korean).flatMap(language =>
        List(
          linesIn(language, 1280.0, 720.0, 720.0 * 0.145) ==== wide,
          linesIn(language, 390.0, 844.0, 390.0 * 0.172) ==== tall,
        ).map(_.log(language.code))
      )
    )
  }

  /** A wide window, a phone, a small phone, a phone on its side and a tablet. */
  private val sizes: List[(Double, Double)] =
    List((1280.0, 720.0), (390.0, 844.0), (320.0, 568.0), (844.0, 390.0), (1024.0, 1366.0))

  private val genSize: Gen[(Double, Double)] = Gen.elementUnsafe(sizes)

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
        layout.letters.forall(letter => math.abs(letter.x) + widthOf(letter) / 2.0 <= limit)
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

  /** The Japanese message has the most lines. */
  def eachLanguageFits: Result = Result.all(
    for {
      language          <- Languages.all
      (width, height)   <- sizes
      (letters, method) <- List("normal letters" -> measure, "high letters" -> measureHigh)
      layout = MessageLayout.of(cardOf(language, "Noah", "Emma".some), width, height)(method)
    } yield Result
      .assert(layout.height <= height * 0.7)
      .log(s"${language.code} with $letters: ${layout.height / height} of the height of $width x $height")
  )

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
  private def fillsShare(card: NewYearCard)(measure: (String, Double) => TextBox): Result = {
    val width   = 390.0
    val letters = MessageLayout.of(card, width, 844.0)(measure).letters.filter(_.role === LineRole.Greeting)
    val lefts   = letters.map(letter => letter.x - measure(letter.text, letter.size).width / 2.0)
    val rights  = letters.map(letter => letter.x + measure(letter.text, letter.size).width / 2.0)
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
      val box = measure(text, size)
      box.copy(width = box.width * (if (text.length > 1) 0.9 else 1.0))
    }

  /** The letters are so wide that some lines of each message are too long. */
  private def measureWide(text: String, size: Double): TextBox = {
    val box = measure(text, size)
    box.copy(width = box.width * 2.0)
  }

  def sameSize: Property =
    for {
      card <- NewYearGens.genCard.forAll
      size <- genSize.forAll
      (width, height) = size
      letters         = MessageLayout.of(card, width, height)(measureWide).letters
    } yield Result.all(
      List(LineRole.NewYear, LineRole.Wish).map(role =>
        letters.filter(_.role === role).map(_.size).distinct.length ==== 1
      )
    )

  /** How far the light edge around a letter goes out from it. */
  private def edgeOf(letter: PlacedLetter): Double =
    letter.size * (if (letter.role === LineRole.NewYear) 0.075 else 0.1)

  /** The free place to the side between 2 letters. It is negative when one is above the other. */
  private def besideOf(one: PlacedLetter, other: PlacedLetter)(measure: (String, Double) => TextBox): Double =
    math.abs(one.x - other.x) -
      (measure(one.text, one.size).width + measure(other.text, other.size).width) / 2.0

  /** The free place between a letter and a lower one. It is negative when a part of both is at the same height. */
  private def belowOf(upper: PlacedLetter, lower: PlacedLetter)(measure: (String, Double) => TextBox): Double =
    (lower.y - measure(lower.text, lower.size).above) - (upper.y + measure(upper.text, upper.size).below)

  /** Each letter has free place above it, up to the letters that are above it. A letter above or below a space has nothing
    * to touch there, see [[freePlace]]. But the light edges of a name and of a letter beside it do not meet.
    */
  private def apart(card: NewYearCard, width: Double, height: Double)(
    measure: (String, Double) => TextBox
  ): Result = {
    val letters = MessageLayout.of(card, width, height)(measure).letters
    Result.all(
      for {
        upper <- letters
        lower <- letters
        hasName = upper.role === LineRole.Greeting || lower.role === LineRole.Signature
        sides   = if (hasName) edgeOf(upper) + edgeOf(lower) else 0.0
        // The numbers are not exact, so 2 letters whose sides only meet are not above each other.
        if upper.y < lower.y && besideOf(upper, lower)(measure) < sides - 1.0e-6
        between = belowOf(upper, lower)(measure)
      } yield Result
        .assert(between >= math.min(upper.size, lower.size) * 0.05 - 1.0e-6)
        .log(s"$between between `${upper.text}` at ${upper.y} and `${lower.text}` at ${lower.y}")
    )
  }

  def noTouch: Property =
    for {
      card <- NewYearGens.genCard.forAll
      size <- genSize.forAll
      (width, height) = size
    } yield apart(card, width, height)(measureHigh)

  /** The 2 cards of issue #51. The receiver is above the space after `Szczęśliwego`, and the sender is below the one after
    * `dia`.
    */
  def noTouchAtSpace: Result = Result.all(
    List(
      ("pl", "Kevin", "케빈", "{name}"),
      ("pt-BR", "\\", "Kevin", "Olá, {name}!"),
    ).map {
      case (code, from, to, text) =>
        val card = for {
          language <- Language.parse(code)
          greeting <- language.message.greetings.toList.find(_.text.value === text)
        } yield cardOf(language, from, none).copy(to = Receiver(PersonName.unsafeFrom(to), greeting).some)
        card.fold(Result.failure)(apart(_, 1280.0, 720.0)(measureHigh)).log(code)
    }
  )

  /** The boxes of the real fonts for the greeting `j,` and the large line in Nepali, with letters of the size 1. */
  private val nepaliBoxes: Map[String, TextBox] = Map(
    "j"        -> TextBox(0.291, 0.560, 0.263),
    ","        -> TextBox(0.314, 0.103, 0.182),
    " "        -> TextBox(0.237, 0.000, 0.000),
    "नयाँ"     -> TextBox(1.751, 1.131, 0.016),
    "वर्षको"   -> TextBox(2.666, 1.109, 0.016),
    "शुभकामना" -> TextBox(4.624, 0.795, 0.386),
    "!"        -> TextBox(0.254, 0.615, 0.041),
  )

  private def measureNepali(text: String, size: Double): TextBox =
    nepaliBoxes.get(text).fold(measure(text, size))(_.scaled(size))

  /** The card of issue #59. `j,` is between the last 2 words of the large line. */
  def nameBesideLetter: Result = {
    val card = for {
      language <- Language.parse("ne")
      greeting <- language.message.greetings.toList.find(_.text.value === "{name},")
    } yield cardOf(language, "Noah", none).copy(to = Receiver(PersonName.unsafeFrom("j"), greeting).some)
    card.fold(Result.failure)(apart(_, 1280.0, 720.0)(measureNepali))
  }

  /** The approved English card has light edges that meet. So only the lines with a name go farther apart. Here, 1 kind of letter
    * is higher than the other ones, and in some language it is beside a letter of the line above it.
    */
  def besideWithNoName: Result = {
    def isBeside(card: NewYearCard, high: String): Boolean = {
      def oneHigh(text: String, size: Double): TextBox = (if (text === high) measureHigh else measure) (text, size)

      val letters = MessageLayout.of(card, 1280.0, 720.0)(oneHigh).letters.filter(_.role === LineRole.Wish)
      letters.filter(_.text === high).exists { lower =>
        letters.exists { upper =>
          val beside = besideOf(upper, lower)(oneHigh)
          upper.y < lower.y && beside > -1.0e-6 && beside < edgeOf(upper) + edgeOf(lower) - 1.0e-6 &&
          belowOf(upper, lower)(oneHigh) < -1.0e-6
        }
      }
    }
    Result.assert(
      Languages.all.exists { language =>
        val card = cardOf(language, "Noah", none)
        LetterPieces.split(language.message.wish.plain).distinct.filter(_ =!= " ").exists(isBeside(card, _))
      }
    )
  }

  /** Only the last line of the English and the Korean wish has a high letter. */
  private def measureLast(text: String, size: Double): TextBox =
    (if (List("b", "바").contains(text)) measureHigh else measure) (text, size)

  def sameDistance: Property =
    for {
      card <- NewYearGens.genCard.forAll
      size <- genSize.forAll
      font <- Gen.elementUnsafe(List(measure, measureHigh, measureLast)).forAllWithLog(_ => "a font")
      (width, height) = size
      layout          = MessageLayout.of(card, width, height)(font)
      lines           = layout.letters.filter(_.role === LineRole.Wish).map(_.y).distinct.sorted
      distances       = lines.zip(lines.drop(1)).map { case (one, other) => other - one }
    } yield Result
      .assert(distances.zip(distances.drop(1)).forall { case (one, other) => math.abs(one - other) < 1.0e-6 })
      .log(distances.show)

  def keepsHeight: Result = {
    val card                                                                =
      cardOf(Languages.English.language, "Noah", "Emma".some)
    def both(width: Double, height: Double): (MessageLayout, MessageLayout) =
      (MessageLayout.of(card, width, height)(measure), MessageLayout.of(card, width, height)(measureHigh))
    def largest(layout: MessageLayout): Double                              =
      layout.letters.map(_.size).maxOption.getOrElse(0.0)
    val (wide, wideHigh)                                                    = both(1280.0, 720.0)
    val (tall, tallHigh)                                                    = both(390.0, 844.0)
    Result.all(
      List(
        // The normal message fills the place between the sun and the sea.
        Result.assert(math.abs(wideHigh.height - wide.height) < 1.0e-6).log(s"${wideHigh.height} and ${wide.height}"),
        Result.assert(largest(wideHigh) < largest(wide)),
        // A phone has more place, so the message can be higher, up to half of the picture.
        Result.assert(tallHigh.height > tall.height && tallHigh.height <= 422.0 + 1.0e-6).log(s"${tallHigh.height}"),
      )
    )
  }

  def freePlace: Result = {
    val card                                              = cardOf(Languages.English.language, "Noah", "Emma".some)
    def layout(high: Set[String]): List[(Double, Double)] =
      MessageLayout
        .of(card, 1280.0, 720.0)((text, size) => (if (high(text)) boxOf(1.23, 0.22) else measure) (text, size))
        .letters
        .map(letter => (letter.y, letter.size))
    Result.all(
      List(
        // `H` and `!` are the ends of the large line, and the short greeting is only above its middle.
        layout(Set("H", "!")) ==== layout(Set.empty),
        Result.assert(layout(Set("w")) =!= layout(Set.empty)),
      )
    )
  }
}
