package kevinlee.newyear.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import io.circe.parser

import java.nio.file.{Files, Path, Paths}

/** The licenses of the fonts and of the libraries ask for their notices in each copy, so the site publishes them. An
  * update of a package can change its notice, and no compiler finds it. So these tests compare the files with the packages
  * in `node_modules`.
  */
object LicenseNoticesSpec extends Properties {

  override def tests: List[Test] = List(
    example("each font has the copyright notice of its package, and there are no other notices", fontNotices),
    example("the license of the fonts is the one of each package", fontLicense),
    example("each npm library that is not a font has its name in the notices", libraryNames),
    example("qrcode-generator has its copyright notice and the MIT License", qrCodeGenerator),
  )

  private val FontScope: String = "@fontsource/"

  /** The tests run in the root folder of the repository. */
  private val assets: Path   = Paths.get("static", "public", "assets")
  private val packages: Path = Paths.get("node_modules")

  private def fontLicenses: String    = Files.readString(assets.resolve("font-licenses.txt"))
  private def libraryLicenses: String = Files.readString(assets.resolve("library-licenses.txt"))

  /** The packages whose files are in the built site. */
  private def dependencies: List[String] =
    parser
      .parse(Files.readString(Paths.get("package.json")))
      .toOption
      .flatMap(_.hcursor.downField("dependencies").keys)
      .toList
      .flatten

  private def fonts: List[String] = dependencies.filter(_.startsWith(FontScope))

  private def licenseOf(font: String): String = Files.readString(packages.resolve(font).resolve("LICENSE"))

  /** The packages break the lines at different places. */
  private def oneLine(text: String): String = text.split("\\s+").filter(_.nonEmpty).mkString(" ")

  private def from(start: String, text: String): String = oneLine(text.drop(text.indexOf(start)))

  /** The text before the sentence about the license. */
  private def noticeOf(font: String): String =
    oneLine(licenseOf(font).linesIterator.takeWhile(!_.startsWith("This Font Software")).mkString("\n"))

  /** `Gochi Hand: Copyright ...` is the notice of the package `@fontsource/gochi-hand`. */
  private def publishedNotices: List[(String, String)] =
    fontLicenses
      .linesIterator
      .takeWhile(!_.startsWith("-----"))
      .map(_.split(": ", 2).toList)
      .collect { case List(name, notice) => (FontScope + name.toLowerCase.replace(' ', '-')) -> notice }
      .toList

  def fontNotices: Result = Result.all(
    List(
      Result.assert(fonts.nonEmpty),
      publishedNotices.sorted ==== fonts.map(font => font -> noticeOf(font)).sorted,
    )
  )

  def fontLicense: Result = {
    val published = from("PREAMBLE", fontLicenses)
    Result.all(fonts.map(font => (from("PREAMBLE", licenseOf(font)) ==== published).log(font)))
  }

  def libraryNames: Result = {
    val lines = libraryLicenses.linesIterator.toList
    dependencies
      .filterNot(_.startsWith(FontScope))
      .filterNot(name => lines.exists(_.startsWith(name + ": "))) ==== Nil
  }

  // The package has no license file, only a comment with the copyright notice and a link to the MIT License.
  // The code of this site is under the same license, so its file has the text.
  def qrCodeGenerator: Result = {
    val script    = Files.readString(packages.resolve("qrcode-generator/dist/qrcode.mjs"))
    val copyright = script.linesIterator.map(_.stripPrefix("//").trim).find(_.startsWith("Copyright"))
    val license   = from("Permission is hereby granted", Files.readString(Paths.get("LICENSE")))
    Result.all(
      List(
        Result.assert(script.contains("Licensed under the MIT license")),
        from("Copyright", libraryLicenses).some ==== copyright.map(_ + " " + license),
      )
    )
  }
}
