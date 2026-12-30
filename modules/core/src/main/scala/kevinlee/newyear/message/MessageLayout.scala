package kevinlee.newyear.message

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.newyear.model.{NewYearCard, TextDirection}

/** The shape of the picture. */
enum CardShape derives Eq, Show {
  case Wide
  case Tall
}

object CardShape {
  def of(width: Double, height: Double): CardShape = if (width < height * 0.9) CardShape.Tall else CardShape.Wide
}

/** What a line of the message is. It gives the line its size and its color. */
enum LineRole derives Eq, Show {
  case Greeting
  case NewYear
  case Wish
  case Signature
}

/** A line of the message. `scale` is the size of its letters, and `gap` is the distance from the line above it, both in
  * units of the largest letters.
  */
final case class MessageLine(text: String, role: LineRole, scale: Double, gap: Double) derives Eq, Show

/** A piece of a line that rises alone, mostly 1 letter. `x` is its middle from the middle of the picture, `y` is its base
  * line from the top of the message, and `size` is in pixels. `index` is its place in the order of reading.
  */
final case class PlacedLetter(
  text: String,
  direction: TextDirection,
  x: Double,
  y: Double,
  size: Double,
  role: LineRole,
  index: Int,
) derives Eq,
      Show

final case class MessageLayout(letters: List[PlacedLetter], height: Double) derives Eq, Show

object MessageLayout {

  /** The part of the width of the picture that a line can have. A longer line gets smaller letters. */
  val WidthShare: Double = 0.88

  /** The lines of a card. With no receiver, it has no greeting. */
  def linesOf(card: NewYearCard, shape: CardShape): List[MessageLine] = {
    val texts           = card.language.message
    val tall            = shape === CardShape.Tall
    val (newYear, wish) = if (tall) (texts.newYearTall, texts.wishTall) else (texts.newYear, texts.wish)
    val greeting        =
      card.to.map(to => MessageLine(to.greeting.text.fill(to.name.value), LineRole.Greeting, 0.42, 0.5))
    greeting.toList ++
      newYear.lines.map(MessageLine(_, LineRole.NewYear, 1.0, 0.92)) ++
      wish.lines.zipWithIndex.map {
        case (line, index) =>
          MessageLine(line, LineRole.Wish, if (tall) 0.37 else 0.4, if (index === 0) 0.62 else 0.43)
      } ++
      List(MessageLine(texts.signature.fill(card.from.value), LineRole.Signature, 0.38, 0.6))
  }

  /** The parts of the message as texts, for a page with no picture. */
  def partsOf(card: NewYearCard): List[(LineRole, String)] = {
    val texts = card.language.message
    card.to.map(to => LineRole.Greeting -> to.greeting.text.fill(to.name.value)).toList ++
      List(
        LineRole.NewYear   -> texts.newYear.plain,
        LineRole.Wish      -> texts.wish.plain,
        LineRole.Signature -> texts.signature.fill(card.from.value),
      )
  }

  /** The whole message as a text, for a screen reader. */
  def textOf(card: NewYearCard): List[String] = partsOf(card).map { case (_, text) => text }

  /** A piece with its place in the order of reading, or a space. */
  final private case class Piece(text: String, direction: TextDirection, index: Option[Int])

  /** The pieces of a line from left to right. The indexes start at `first`, and a space has none. */
  private def piecesOf(line: String, direction: TextDirection, first: Int): List[Piece] = {
    val runs    = ReadingOrder.runs(line, direction)
    val (_, ps) = runs.foldLeft((first, List.empty[(Int, List[Piece])])) {
      case ((next, done), run) =>
        val (after, pieces) = LetterPieces.split(run.text).foldLeft((next, List.empty[Piece])) {
          case ((n, acc), " ") => (n, Piece(" ", run.direction, none[Int]) :: acc)
          case ((n, acc), text) => (n + 1, Piece(text, run.direction, n.some) :: acc)
        }
        // `pieces` has the last piece first, which is the order from left to right of a text from right to left.
        val visual          = run.direction match {
          case TextDirection.LeftToRight => pieces.reverse
          case TextDirection.RightToLeft => pieces
        }
        (after, (run.fromLeft, visual) :: done)
    }
    ps.sortBy { case (fromLeft, _) => fromLeft }.flatMap { case (_, pieces) => pieces }
  }

  /** The places of the letters in a picture. `measure` gives the width of a text with letters of a size in pixels. The width
    * must grow in step with the size.
    */
  def of(card: NewYearCard, width: Double, height: Double)(measure: (String, Double) => Double): MessageLayout = {
    val shape     = CardShape.of(width, height)
    val tall      = shape === CardShape.Tall
    val unit      = math.min(width * (if (tall) 0.172 else 0.118), height * (if (tall) 0.125 else 0.145))
    val direction = card.language.direction
    // The spaces of the Korean font are narrow.
    val space     = if (card.language.code === "ko") 1.4 else 1.0

    val (_, bottom, letters) = linesOf(card, shape).foldLeft((0, 0.0, List.empty[PlacedLetter])) {
      case ((first, above, done), line) =>
        val wanted = unit * line.scale
        val pieces = piecesOf(line.text, direction, first)
        val widths = pieces.map(piece => measure(piece.text, wanted) * (if (piece.index.isEmpty) space else 1.0))
        // The sum has the wide spaces, and each letter has the width that it has alone, as in the picture.
        val fit    = math.min(1.0, width * WidthShare / widths.sum)
        val size   = wanted * fit
        val y      = above + unit * line.gap
        val sized  = pieces.zip(widths.map(_ * fit))
        val start  = -sized.map { case (_, w) => w }.sum / 2.0
        val lefts  = sized.scanLeft(start) { case (x, (_, w)) => x + w }
        val placed = sized.zip(lefts).flatMap {
          case ((piece, w), x) =>
            piece.index.map(PlacedLetter(piece.text, piece.direction, x + w / 2.0, y, size, line.role, _))
        }
        (first + placed.length, y, done ++ placed)
    }
    MessageLayout(letters, bottom + unit * 0.12)
  }
}
