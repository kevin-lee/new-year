package kevinlee.newyear.gen

import cats.data.NonEmptyList
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

object GenerateSiteSpec extends Properties {

  override def tests: List[Test] = List(
    example("with no setting, the pages have no Google tag", noSetting),
    example("with an ID, the pages have the Google tag", withId),
    example("an ID that is not valid stops the build, and the pages do not change", invalidId),
    example("a folder that is not there gives an error with the path", noFolder),
  )

  private val analytics: Analytics = Analytics(NonEmptyList.of(Analytics.MeasurementId("G-ABC123")))

  private def emptyRoot: Path = Files.createTempDirectory("new-year-gen")

  /** The texts of `index.html` and `card.html`. */
  private def pages(root: Path): List[String] =
    List("index.html", "card.html").map(name =>
      new String(Files.readAllBytes(root.resolve(name)), StandardCharsets.UTF_8)
    )

  private def expected(analytics: Option[Analytics]): List[String] =
    List(IndexHtml.render(analytics), IndexHtml.renderCard(analytics))

  def noSetting: Result = {
    val root = emptyRoot
    Result.all(
      List(
        GenerateSite.generate(none[String], root) ==== Right(None),
        pages(root) ==== expected(none[Analytics]),
        GenerateSite.report(none[Analytics]) ====
          "Generated index.html and card.html with no Google Analytics, because GA_TRACKING_ID is not set.",
      )
    )
  }

  def withId: Result = {
    val root = emptyRoot
    Result.all(
      List(
        GenerateSite.generate("G-ABC123".some, root) ==== Right(Some(analytics)),
        pages(root) ==== expected(analytics.some),
        GenerateSite.report(
          analytics.some
        ) ==== "Generated index.html and card.html with Google Analytics for G-ABC123.",
      )
    )
  }

  def invalidId: Result = {
    val root = emptyRoot
    val _    = GenerateSite.generate(none[String], root)
    Result.all(
      List(
        GenerateSite.generate("G-ABC123,UA-1".some, root) ==== Left(GenError.InvalidMeasurementIds(List("UA-1"))),
        pages(root) ==== expected(none[Analytics]),
      )
    )
  }

  def noFolder: Result = {
    val root = emptyRoot.resolve("missing")
    GenerateSite.generate(none[String], root) match {
      case Left(error) =>
        val message = GenError.message(error)
        Result.assert(message.startsWith(s"Cannot write ${root.resolve("index.html").toString}: ")).log(message)
      case Right(_) => Result.failure.log("the folder is not there, so the write must fail")
    }
  }
}
