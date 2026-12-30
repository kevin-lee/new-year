package kevinlee.newyear.gen

import cats.syntax.all.*
import hedgehog.{Range as _, *}
import hedgehog.runner.*
import kevinlee.newyear.i18n.{Language, Languages}
import kevinlee.newyear.message.{AlphabetFont, MessageFont}
import kevinlee.newyear.model.Graphemes

import java.nio.file.{Files, Paths}

/** The browser loads a font only when `unicode-range` in its style sheet has a letter of the page. A font with no
  * `unicode-range` loads also for a letter that it does not have. So these tests read the style sheets.
  */
object FontStylesSpec extends Properties {

  override def tests: List[Test] = List(
    example("each font in the style sheets tells the browser which letters it has", allHaveRanges),
    example("the page takes only the 2 fonts for English and Korean from the style sheets of the packages", imports),
    example("each font of a script has the same parts of Unicode as in MessageFont", sameRanges),
    example("a letter is in only one of the files of Playpen Sans", oneFile),
    example("a name loads only the files of Playpen Sans with its letters", playful),
    example("a name in a script with its own font loads only that font", scripts),
    example("each letter on the card of each language is in a font that the page loads", allLanguages),
  )

  /** One `@font-face` rule. */
  final private case class FontFace(family: String, file: String, ranges: List[Range])

  private object FontFace {
    extension (face: FontFace) {
      def has(code: Int): Boolean = face.ranges.exists(_.contains(code))
    }
  }

  /** The tests run in the root folder of the repository. */
  private def css(name: String): String = Files.readString(Paths.get("static", "styles", name))

  private val Rule       = """@font-face\s*\{([^}]*)\}""".r
  private val Family     = """font-family:\s*"([^"]+)"""".r
  private val File       = """/files/([^/"]+)-400-normal\.woff2""".r
  private val CodeRanges = """unicode-range:\s*([^;]+);""".r
  private val CodeRange  = """U\+([0-9A-Fa-f]+)(?:-([0-9A-Fa-f]+))?""".r
  private val Import     = """@import "(@fontsource/[^"]+)"""".r

  private def code(hex: String): Int = Integer.parseInt(hex, 16)

  private def rangesOf(text: String): List[Range] =
    CodeRange
      .findAllMatchIn(text)
      .map(part => code(part.group(1)) to code(Option(part.group(2)).getOrElse(part.group(1))))
      .toList

  /** The rules in the order of the file. */
  private val faces: List[FontFace] = Rule
    .findAllMatchIn(css("font-scripts.css"))
    .map(_.group(1))
    .map { rule =>
      FontFace(
        Family.findFirstMatchIn(rule).foldMap(_.group(1)),
        File.findFirstMatchIn(rule).foldMap(_.group(1)),
        CodeRanges.findFirstMatchIn(rule).toList.flatMap(found => rangesOf(found.group(1))),
      )
    }
    .toList

  /** The characters that hold letters together or apart, and the circle that the browser shows for a sign with no letter.
    * They belong to no script, so many fonts have them.
    */
  private val Shared: Set[Int] = Set(0x200c, 0x200d, 0x25cc)

  /** The fonts whose style sheets come from their packages. */
  private val FromPackages: Set[String] = Set("Gochi Hand", "Gaegu")

  private def codesOf(ranges: List[Range]): Set[Int] = ranges.flatten.toSet -- Shared

  def allHaveRanges: Result = Result.all(
    List(
      faces.filter(face => face.family.isEmpty || face.file.isEmpty || face.ranges.isEmpty) ==== Nil,
      Result.assert(faces.nonEmpty),
      Result.assert(!css("main.css").contains("@font-face")),
    )
  )

  // Gochi Hand is the first font of the site, so each page loads it. The style sheet of Gaegu has a `unicode-range`.
  def imports: Result =
    Import.findAllMatchIn(css("main.css")).map(_.group(1)).toList ====
      List("@fontsource/gochi-hand/latin-400.css", "@fontsource/gaegu/700.css")

  def sameRanges: Result = {
    val inMessageFont = MessageFont.ScriptFonts.filterNot { case (family, _) => FromPackages(family) }
    val inStyles      = faces.filter(_.family =!= "Playpen Sans")
    Result.all(
      (inStyles.map(_.family).sorted ==== inMessageFont.map { case (family, _) => family }.sorted) ::
        inMessageFont.map {
          case (family, ranges) =>
            Result
              .assert(codesOf(inStyles.filter(_.family === family).flatMap(_.ranges)) === codesOf(ranges))
              .log(family)
        }
    )
  }

  /** The accents that a browser puts on a letter. The letter and its accent must come from the same file. */
  private def isAccent(code: Int): Boolean = code >= 0x0300 && code <= 0x036f

  def oneFile: Result = {
    val codes = faces.filter(_.family === "Playpen Sans").flatMap(_.ranges.flatten.distinct).filterNot(isAccent)
    codes.diff(codes.distinct).distinct.map(Integer.toHexString) ==== Nil
  }

  /** The files that the page loads for the letters of `text` that are not basic Latin. They come from the first font
    * family with the letter. `document.fonts.load` loads each file of the family whose range has the letter.
    */
  private def filesFor(font: MessageFont, text: String): List[String] =
    Graphemes
      .codePoints(text)
      .filter(code => code > 0x7f && !Shared(code))
      .flatMap(code => font.families.map(name => faces.filter(f => f.family === name && f.has(code))).find(_.nonEmpty))
      .flatten
      .map(_.file)
      .distinct
      .sorted

  private def expect(files: (String, List[String])*): Result = Result.all(files.toList.map {
    case (name, names) =>
      (name -> filesFor(MessageFont.of(Languages.English.language, name), name)) ==== (name -> names)
  })

  def playful: Result = {
    val latin = "playpen-sans-latin"
    Result.all(
      List(
        expect(
          "Иван"      -> List("playpen-sans-cyrillic"),
          "Әлия"      -> List("playpen-sans-cyrillic", "playpen-sans-cyrillic-ext"),
          "Ελένη"     -> List("playpen-sans-greek"),
          "Łukasz ó"  -> List(latin, "playpen-sans-latin-ext"),
          // Not Latin Extended, which is large and has some of these letters too.
          "Nguyễn đô" -> List(latin, "playpen-sans-vietnamese"),
        ),
        // No file has these letters. The browser builds them from the letters and the accents of the Latin file.
        filesFor(MessageFont(AlphabetFont.Playful, none), "\u01f4\u01fb\u1e09\u1e8d") ==== List(latin),
        // The space and the basic Latin letters are in each file, and they come from the Latin one.
        (' ' :: ('A' to 'Z').toList ++ ('a' to 'z'))
          .flatMap(letter => faces.filter(face => face.has(letter.toInt)).map(_.file))
          .distinct ==== List(latin),
      )
    )
  }

  def scripts: Result = expect(
    "မြ"    -> List("padauk-myanmar"),
    "สมชาย" -> List("playpen-sans-thai-thai"),
    "ນາງ"   -> List("noto-serif-lao-lao"),
    "សុខ"   -> List("noto-serif-khmer-khmer"),
    "გია"   -> List("noto-serif-georgian-georgian"),
    "Արամ"  -> List("noto-serif-armenian-armenian"),
    "கவி"   -> List("kavivanar-tamil"),
    "محمد"  -> List("playpen-sans-arabic-arabic"),
    "דנה"   -> List("playpen-sans-hebrew-hebrew"),
  )

  /** The letters of Gochi Hand after the basic Latin ones. Its style sheet does not tell them. */
  private val InGochiHand: Set[Int] = (0xa0 to 0xff).toSet ++ "ıŒœ‘’“”„–—…".map(_.toInt)

  /** The parts of Unicode of the Japanese and Chinese fonts: the marks, the Japanese letters, the Chinese characters and the
    * wide forms.
    */
  private val InHanFonts: List[Range] = List(0x3000 to 0x30ff, 0x4e00 to 0x9fff, 0xff00 to 0xff60)

  private def allTextsOf(language: Language): List[String] = {
    val message = language.message
    message.greetings.toList.map(_.text.value) ++ List(
      message.newYear.plain,
      message.wish.plain,
      message.signature.value
    ) ++
      language.places.all ++ language.calendar.all ++ language.buttons.all
  }

  def allLanguages: Result = Result.all(Languages.all.map { language =>
    val font                        = MessageFont.of(language)
    val ranges                      = MessageFont.ScriptFonts.flatMap { case (_, parts) => parts } ++
      font.han.toList.flatMap(_ => InHanFonts) ++
      faces.filter(face => font.families.contains(face.family)).flatMap(_.ranges)
    def hasFont(code: Int): Boolean =
      (font.alphabet === AlphabetFont.Marker && InGochiHand(code)) || ranges.exists(_.contains(code))
    val missing                     = Graphemes
      .codePoints(allTextsOf(language).mkString)
      .distinct
      .filter(code => code > 0x7f && !Shared(code) && !hasFont(code))
    (language.code -> missing.map(Integer.toHexString)) ==== (language.code -> Nil)
  })
}
