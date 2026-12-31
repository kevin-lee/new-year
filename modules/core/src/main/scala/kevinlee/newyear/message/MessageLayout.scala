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

object LineRole {
  extension (role: LineRole) {

    /** How far the light edge around a letter goes out from it, as a part of the size of the letter. */
    def edge: Double = role match {
      case LineRole.NewYear => 0.075
      case LineRole.Greeting | LineRole.Wish | LineRole.Signature => 0.1
    }
  }
}

/** A line of the message. `scale` is the size of its letters, and `gap` is the distance from the line above it, both in
  * units of the largest letters. A script with high letters gets a larger distance, see [[MessageLayout.of]].
  */
final case class MessageLine(text: String, role: LineRole, scale: Double, gap: Double) derives Eq, Show

/** The box around the letters of a text: its width, and how far the letters go above and below their base line. */
final case class TextBox(width: Double, above: Double, below: Double) derives Eq, Show

object TextBox {
  extension (box: TextBox) {
    def scaled(share: Double): TextBox = TextBox(box.width * share, box.above * share, box.below * share)
  }
}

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

  /** The part of the height of the picture that is free for each message. In a tall picture, most messages need less. */
  private val HeightShare: Double = 0.5

  /** The largest part of the height of the picture that a message can have. On a tablet, the English one has 0.675. */
  private val MaxHeightShare: Double = 0.7

  /** The place below the last base line, in units of the largest letters. */
  private val Bottom: Double = 0.12

  /** The free place between a letter and the letter below it, as a part of the smaller one. */
  private val FreePlace: Double = 0.05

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

  /** The parts of the message for a page with no picture. Each part has its pieces, see `Language.piecesOf`. */
  def partsOf(card: NewYearCard): List[(LineRole, List[String])] = {
    val texts = card.language.message
    card.to.map(to => LineRole.Greeting -> List(to.greeting.text.fill(to.name.value))).toList ++
      List(
        LineRole.NewYear   -> card.language.piecesOf(texts.newYearTall),
        LineRole.Wish      -> card.language.piecesOf(texts.wishTall),
        LineRole.Signature -> List(texts.signature.fill(card.from.value)),
      )
  }

  /** The whole message as a text, for a screen reader. */
  def textOf(card: NewYearCard): List[String] = partsOf(card).map { case (_, pieces) => pieces.mkString }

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

  /** A piece with its box. `left` is the left edge of the box, from the middle of the picture. */
  final private case class BoxedPiece(piece: Piece, box: TextBox, left: Double)

  /** A line in the middle of the picture. `size` is the size of its letters. */
  final private case class Row(line: MessageLine, size: Double, pieces: List[BoxedPiece])

  private object Row {

    def of(line: MessageLine, size: Double, pieces: List[(Piece, TextBox)]): Row = {
      val lefts = pieces.scanLeft(-pieces.map { case (_, box) => box.width }.sum / 2.0) {
        case (left, (_, box)) => left + box.width
      }
      Row(line, size, pieces.zip(lefts).map { case ((piece, box), left) => BoxedPiece(piece, box, left) })
    }

    extension (row: Row) {
      def width: Double = row.pieces.map(_.box.width).sum

      def scaled(share: Double): Row = Row(
        row.line,
        row.size * share,
        row.pieces.map(boxed => BoxedPiece(boxed.piece, boxed.box.scaled(share), boxed.left * share)),
      )
    }
  }

  /** Makes a line that is wider than `width` smaller, and the other lines of its kind too. */
  private def fitted(rows: List[Row], width: Double): List[Row] =
    rows.map { row =>
      val widest = rows.filter(_.line.role === row.line.role).map(_.width).maxOption.getOrElse(0.0)
      if (widest > width) row.scaled(width / widest) else row
    }

  /** The free place that a letter needs at its sides, up to the letters of the other line. A short name can be above or below
    * a space of the other line, and without this place it goes down between 2 words, where the light edges meet. The lines
    * with no name are the same in each card of a language, and their light edges can meet.
    */
  private def sidesOf(upper: Row, lower: Row): Double =
    if (upper.line.role === LineRole.Greeting || lower.line.role === LineRole.Signature)
      upper.size * upper.line.role.edge + lower.size * lower.line.role.edge
    else 0.0

  /** The smallest distance between the base lines of 2 lines, so that no letter touches a letter above it. */
  private def nearest(upper: Row, lower: Row): Double = {
    val sides  = sidesOf(upper, lower)
    val depths = for {
      one   <- upper.pieces
      other <- lower.pieces
      if one.left < other.left + other.box.width + sides && other.left < one.left + one.box.width + sides
    } yield one.box.below + other.box.above
    depths.maxOption.fold(0.0)(_ + FreePlace * math.min(upper.size, lower.size))
  }

  /** The distance of each line from the line above it. The lines of 1 text have the same distance. */
  private def distancesOf(rows: List[Row], unit: Double): List[Double] = {
    val before    = none[Row] :: rows.map(_.some)
    val distances = rows.zip(before).map {
      case (row, upper) => (row, upper, math.max(unit * row.line.gap, upper.fold(0.0)(nearest(_, row))))
    }
    distances.map {
      case (row, upper, distance) =>
        val sameText = distances.collect {
          case (other, Some(above), needed) if other.line.role === row.line.role && above.line.role === row.line.role =>
            needed
        }
        if (upper.exists(_.line.role === row.line.role)) sameText.maxOption.getOrElse(distance) else distance
    }
  }

  /** The places of the letters in a picture. `measure` gives the box of a text with letters of a size in pixels. The box
    * must grow in step with the size.
    *
    * A script with high letters, for example Devanagari, needs more distance between the lines, and the Japanese message has more
    * lines than the other ones. When the message then has no place between the sun and the sea, all of it gets smaller.
    */
  def of(card: NewYearCard, width: Double, height: Double)(measure: (String, Double) => TextBox): MessageLayout = {
    val shape     = CardShape.of(width, height)
    val tall      = shape === CardShape.Tall
    val unit      = math.min(width * (if (tall) 0.172 else 0.118), height * (if (tall) 0.125 else 0.145))
    val direction = card.language.direction
    // The spaces of the Korean font are narrow.
    val space     = if (card.language.code === "ko") 1.4 else 1.0

    val (_, wanted) = linesOf(card, shape).foldLeft((0, List.empty[Row])) {
      case ((first, done), line) =>
        val size   = unit * line.scale
        // The width of a line has the wide spaces, and each letter has the width that it has alone, as in the picture.
        val pieces = piecesOf(line.text, direction, first).map { piece =>
          val box = measure(piece.text, size)
          (piece, if (piece.index.isEmpty) box.copy(width = box.width * space) else box)
        }
        (first + pieces.count { case (piece, _) => piece.index.isDefined }, done :+ Row.of(line, size, pieces))
    }
    val rows        = fitted(wanted, width * WidthShare)
    val distances   = distancesOf(rows, unit)
    val normal      = unit * (rows.map(_.line.gap).sum + Bottom)
    val whole       = distances.sum + unit * Bottom
    val free        = math.min(math.max(normal, height * HeightShare), height * MaxHeightShare)
    val share       = math.min(1.0, free / whole)
    val baseLines   = distances.scanLeft(0.0)(_ + _).drop(1)
    val letters     = rows.zip(baseLines).flatMap {
      case (row, y) =>
        row.pieces.flatMap { boxed =>
          boxed
            .piece
            .index
            .map(
              PlacedLetter(
                boxed.piece.text,
                boxed.piece.direction,
                (boxed.left + boxed.box.width / 2.0) * share,
                y * share,
                row.size * share,
                row.line.role,
                _,
              )
            )
        }
    }
    MessageLayout(letters, whole * share)
  }
}
