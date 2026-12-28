package kevinlee.newyear.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import io.circe.parser

import java.nio.file.{Files, Path, Paths}
import scala.io.Source
import scala.util.Using

/** The licenses of the fonts and of the libraries ask for their notices in each copy, so the site publishes them. An
  * update of a package can change its notice, and no compiler finds it. So these tests compare the files with the packages
  * in `node_modules`. The Scala libraries have no license file in their packages, so the tests compare only their names.
  */
object LicenseNoticesSpec extends Properties {

  override def tests: List[Test] = List(
    example("each font has the copyright notice of its package, and there are no other notices", fontNotices),
    example("the license of the fonts is the one of each package", fontLicense),
    example("each npm library that is not a font has its name in the notices", libraryNames),
    example("each Scala library of the script has its name in the notices, and there are no others", scalaLibraries),
    example("each library has a copyright notice and the text of its license", libraryTexts),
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

  /** The part of one library in `library-licenses.txt`. `artifacts` has the names of its packages in Maven. */
  final private case class LibraryNotice(name: String, artifacts: List[String], license: String, text: String)

  private def field(name: String, part: String): Option[String] =
    part.linesIterator.find(_.startsWith(name + ": ")).map(_.stripPrefix(name + ": "))

  /** Lines of `=` divide the parts. The first part is the introduction, and the last one is the Apache License. */
  private def libraries: List[LibraryNotice] =
    libraryLicenses.split("\\n={10,}\\n").toList.flatMap { part =>
      for {
        name    <- part.linesIterator.nextOption().map(_.takeWhile(_ != ':'))
        license <- field("License", part)
      } yield LibraryNotice(name, field("Artifacts", part).toList.flatMap(_.split(", ")), license, oneLine(part))
    }

  def libraryNames: Result =
    dependencies.filterNot(_.startsWith(FontScope)).diff(libraries.map(_.name)) ==== Nil

  /** The build writes the names of the files, for example `cats-core_sjs1_3-2.13.0.jar`. */
  private def scalaArtifacts: List[String] = {
    val jar = """(.+?)(?:_sjs1)?(?:_3|_2\.13)?-\d.*\.jar""".r
    Using
      .resource(Source.fromResource("web-libraries.txt"))(_.getLines().toList)
      .map {
        case jar(name) => name
        case other => other
      }
      .distinct
      .sorted
  }

  def scalaLibraries: Result = Result.all(
    List(
      Result.assert(scalaArtifacts.contains("cats-core")),
      libraries.flatMap(_.artifacts).sorted ==== scalaArtifacts,
    )
  )

  /** Words that the text of each license has. All libraries with the Apache License share one copy at the end. */
  private val LicenseWords: Map[String, (LibraryNotice => String, String)] = Map(
    "MIT License"          -> (_.text, "Permission is hereby granted, free of charge"),
    "BSD 3-Clause License" -> (_.text, "Redistributions in binary form must reproduce"),
    "Apache License, Version 2.0" -> (
      _ => oneLine(libraryLicenses),
      "TERMS AND CONDITIONS FOR USE, REPRODUCTION, AND DISTRIBUTION"
    ),
  )

  /** The source files of these libraries have notices of others, and their license files do not have them. */
  private val NoticesInSources: List[(String, String)] = List(
    "Scala.js"          -> "Copyright 2009 Google Inc.",
    "Scala.js"          -> "Licensed to the Apache Software Foundation (ASF)",
    "scala-js-snabbdom" -> "Copyright (c) 2015 Simon Friis Vindum",
  )

  def libraryTexts: Result = Result.all(
    libraries.map { library =>
      val hasText = LicenseWords.get(library.license).exists { case (text, words) => text(library).contains(words) }
      Result.assert(hasText && library.text.contains("Copyright")).log(library.name)
    } ++ NoticesInSources.map {
      case (name, notice) =>
        Result.assert(libraries.exists(library => library.name === name && library.text.contains(notice))).log(notice)
    }
  )

  // The package has no license file, only a comment with the copyright notice and a link to the MIT License.
  // The code of this site is under the same license, so its file has the text.
  def qrCodeGenerator: Result = {
    val script    = Files.readString(packages.resolve("qrcode-generator/dist/qrcode.mjs"))
    val copyright = script.linesIterator.map(_.stripPrefix("//").trim).find(_.startsWith("Copyright"))
    val license   = from("Permission is hereby granted", Files.readString(Paths.get("LICENSE")))
    Result.all(
      List(
        Result.assert(script.contains("Licensed under the MIT license")),
        libraries.find(_.name === "qrcode-generator").map(library => from("Copyright", library.text)) ====
          copyright.map(_ + " " + license),
      )
    )
  }
}
