package kevinlee.newyear.languages

import cats.data.{NonEmptyList, ValidatedNel}
import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import io.circe.parser.parse
import io.circe.{Json, JsonObject}

import java.text.Collator
import java.util.Locale

/** A text of a language file with its name. */
final case class NamedText(name: String, text: String) derives Eq, Show

/** The texts of one part of the site, for example of the form. */
final case class Section(name: String, texts: List[NamedText]) derives Eq, Show

/** What a language file has, after the check. With no `site`, the language is only for messages.
  * `parts` are the other texts of the card, see [[LanguageFile.Parts]]. In `message`, a `|` is only the mark for a new line,
  * and a space at this place is there too.
  */
final case class LanguageFile(
  code: String,
  englishName: String,
  nativeName: String,
  greetings: List[NamedText],
  message: List[NamedText],
  parts: List[Section],
  site: Option[List[Section]],
) derives Eq,
      Show

/** Reads and checks the language files. The English file is the model: each other file must have the same texts with the
  * same placeholders. Only the greetings can be different, and the part `site` can have fewer texts, see
  * [[LanguageFile.LibrariesPart]] and [[LanguageFile.SignatureExample]]. The compiler checks the English file, because the
  * generated code gives each text by its name to the types of `core`.
  *
  * A `|` in a file is the place where a new line starts. It is in the place of a space. In a language with no spaces between
  * the words, it is in the place of nothing, and a space before it is a part of the text.
  */
object LanguageFile {

  type Checked[A] = ValidatedNel[LanguageError, A]

  val EnglishCode: String = "en"

  private val Extension: String = ".json"

  /** The version of the format. */
  private val Format: Int = 1

  private val TopFields: Set[String] = Set(
    "format",
    "code",
    "englishName",
    "nativeName",
    "message",
    "places",
    "calendar",
    "buttons",
    "site",
    "backTranslation",
    "confidence",
    "notes",
  )

  /** The parts of the card that have texts, other than the message. */
  private[languages] val Parts: List[String] = List("places", "calendar", "buttons")

  /** The part of the site that a language can leave out. The site then shows its English texts. */
  private[languages] val LibrariesPart: String = "libraries"

  /** The hint with an example of a whole signature. Only a language whose card adds no words to the sender has it. */
  private[languages] val SignatureExample: String = "fromHintExample"

  /** The signature of a card that shows the sender as typed. */
  private val SenderOnly: String = "{sender}"

  /** The texts of the message that have a `|` at each place where a new line starts. */
  private[languages] val Lined: Set[String] = Set("newYear", "newYearTall", "wish", "wishTall")

  private val CanHaveLines: Set[String] = Lined.map("message." + _)

  private val Placeholder = "\\{[^{}]*\\}".r
  private val CodeForm    = "[a-z]{2,3}(-[A-Z][a-z]{3})?(-([A-Z]{2}|[0-9]{3}))?".r
  private val IdForm      = "[a-z0-9]+(-[a-z0-9]+)*".r
  private val NameForm    = "[a-z][A-Za-z0-9]*".r

  private def failed[A](file: String, place: String, problem: String): Checked[A] =
    LanguageError(file, place, problem).invalidNel[A]

  private def ensure(file: String, place: String, holds: Boolean, problem: => String): Checked[Unit] =
    if (holds) ().validNel[LanguageError] else failed(file, place, problem)

  private def placeholders(text: String): List[String] = Placeholder.findAllIn(text).toList.sorted

  /** The name of a file is the code of its language. */
  private def spacingOf(file: String): WordSpacing = WordSpacing.of(file.stripSuffix(Extension))

  /** Whether each part between 2 `|` is a line that the card can show. */
  private def hasLines(spacing: WordSpacing, text: String): Boolean =
    text.split("\\|", -1).forall { part =>
      val line = spacing match {
        case WordSpacing.Spaced => part
        case WordSpacing.Joined => part.stripTrailing
      }
      line.nonEmpty && line.trim === line
    }

  /** The text with the spaces at the places where a new line starts. */
  private def withSpaces(spacing: WordSpacing, text: String): String = spacing match {
    case WordSpacing.Spaced => text.replace("|", " |")
    case WordSpacing.Joined => text
  }

  /** The text at a place, when it is a text that the site can show. */
  private def textOf(file: String, place: String, value: Option[Json]): Checked[String] =
    value.fold(failed[String](file, place, "is missing")) { json =>
      json.asString.fold(failed[String](file, place, "is not a text")) { text =>
        List(
          ensure(file, place, text.nonEmpty, "is empty"),
          ensure(file, place, text.trim === text, "has a space at its start or its end"),
          ensure(file, place, !text.exists(Character.isISOControl), "has a line break or a hidden character"),
          ensure(file, place, !text.contains('|') || CanHaveLines.contains(place), "cannot have a |"),
          ensure(
            file,
            place,
            !text.contains('|') || hasLines(spacingOf(file), text),
            "has a | at its start or its end, or next to a space or to another |",
          ),
          ensure(
            file,
            place,
            !Placeholder.replaceAllIn(text, "").exists("{}".contains(_)),
            "has a { or a } that is not part of a placeholder",
          ),
        ).sequence_.as(text)
      }
    }

  private def objectOf(file: String, place: String, value: Option[Json]): Checked[JsonObject] =
    value.fold(failed[JsonObject](file, place, "is missing"))(
      _.asObject.fold(failed[JsonObject](file, place, "is not an object"))(_.validNel)
    )

  private def textsOf(file: String, place: String, fields: JsonObject): Checked[List[NamedText]] =
    fields.toList.traverse {
      case (name, json) =>
        val here = place + "." + name
        ensure(file, here, NameForm.matches(name), "is not a name that the generated code can have") *>
          textOf(file, here, json.some).map(NamedText(name, _))
    }

  private def sameNames(file: String, place: String, found: List[String], expected: List[String]): Checked[Unit] =
    expected.diff(found).traverse_(name => failed[Unit](file, place + "." + name, "is missing")) *>
      found
        .diff(expected)
        .traverse_(name => failed[Unit](file, place + "." + name, s"is not a text of $EnglishCode$Extension"))

  /** Whether the texts have the names and the placeholders of the English texts. */
  private def sameAs(
    file: String,
    place: String,
    texts: List[NamedText],
    english: List[NamedText],
  ): Checked[Unit] =
    sameNames(file, place, texts.map(_.name), english.map(_.name)) *>
      texts.traverse_ { text =>
        english.find(_.name === text.name).traverse_ { model =>
          val expected = placeholders(model.text)
          ensure(
            file,
            place + "." + text.name,
            placeholders(text.text) === expected,
            if (expected.isEmpty) "must have no placeholder"
            else s"must have ${expected.mkString(" and ")} once, and no other placeholder",
          )
        }
      }

  private def greetingOf(file: String, place: String, json: Json): Checked[NamedText] =
    objectOf(file, place, json.some).andThen { fields =>
      (
        textOf(file, place + ".id", fields("id")).andThen(id =>
          ensure(file, place + ".id", IdForm.matches(id), "can have only lower-case letters, digits and -").as(id)
        ),
        textOf(file, place + ".text", fields("text")).andThen(text =>
          ensure(
            file,
            place + ".text",
            placeholders(text) === List("{name}"),
            "must have {name} once, and no other placeholder",
          ).as(text)
        ),
      ).mapN(NamedText.apply)
    }

  /** The id of the greeting that is only the name. Each language has it. */
  private val NameOnly: String = "name"

  private def greetingsOf(file: String, value: Option[Json]): Checked[List[NamedText]] = {
    val place = "message.greetings"
    value
      .flatMap(_.asArray)
      .fold(failed[List[NamedText]](file, place, "is missing or is not a list"))(items =>
        items.toList.zipWithIndex.traverse { case (json, index) => greetingOf(file, s"$place[$index]", json) }
      )
      .andThen { greetings =>
        val ids = greetings.map(_.name)
        (
          ensure(file, place, ids.distinct.sizeIs == ids.length, "has the same id more than once") *>
            ensure(file, place, ids.lastOption.contains(NameOnly), s"must end with the id \"$NameOnly\"")
        ).as(greetings)
      }
  }

  private def siteOf(file: String, fields: JsonObject): Checked[List[Section]] =
    fields.toList.traverse {
      case (name, json) =>
        val place = "site." + name
        ensure(file, place, NameForm.matches(name), "is not a name that the generated code can have") *>
          objectOf(file, place, json.some).andThen(textsOf(file, place, _)).map(Section(name, _))
    }

  private def contentOf(file: String, top: JsonObject): Checked[LanguageFile] = {
    val header  =
      top
        .keys
        .toList
        .filterNot(TopFields.contains)
        .traverse_(name => failed[Unit](file, name, "is not a field of the format")) *>
        ensure(file, "format", top("format").flatMap(_.asNumber).flatMap(_.toInt).contains(Format), s"is not $Format")
    val code    = textOf(file, "code", top("code")).andThen(code =>
      (
        ensure(file, "code", CodeForm.matches(code), "is not a language code, for example ko or zh-Hant-TW") *>
          ensure(file, "code", file === code + Extension, "is not the name of the file")
      ).as(code)
    )
    val message = objectOf(file, "message", top("message")).andThen(fields =>
      (
        greetingsOf(file, fields("greetings")),
        textsOf(file, "message", fields.remove("greetings"))
          .map(_.map(text => text.copy(text = withSpaces(spacingOf(file), text.text)))),
      ).tupled
    )
    val parts   =
      Parts.traverse(name => objectOf(file, name, top(name)).andThen(textsOf(file, name, _)).map(Section(name, _)))
    val site    = top("site").traverse(json => objectOf(file, "site", json.some).andThen(siteOf(file, _)))
    header *>
      (
        code,
        textOf(file, "englishName", top("englishName")),
        textOf(file, "nativeName", top("nativeName")),
        message,
        parts,
        site,
      ).mapN {
        case (code, englishName, nativeName, (greetings, texts), parts, sections) =>
          LanguageFile(code, englishName, nativeName, greetings, texts, parts, sections)
      }
  }

  private[languages] def read(file: String, content: String): Checked[LanguageFile] =
    parse(content).fold(
      error => failed(file, "", "is not valid JSON: " + error.message),
      json => objectOf(file, "", json.some).andThen(contentOf(file, _)),
    )

  /** The texts for a phone must have the same words as the wide ones. */
  private def sameWords(file: String, message: List[NamedText]): Checked[Unit] = {
    def words(name: String): Option[String] = message.find(_.name === name).map(_.text.replace("|", ""))
    List("newYear", "wish").traverse_(name =>
      ensure(
        file,
        s"message.${name}Tall",
        words(name) === words(name + "Tall"),
        s"does not have the same words as message.$name",
      )
    )
  }

  /** Whether the part `site` has all texts of the English one, other than the ones that this language can or must leave out. */
  private def sameSite(language: LanguageFile, sections: List[Section], english: List[Section]): Checked[Unit] = {
    val file          = language.code + Extension
    val senderAsTyped = language.message.exists(text => text.name === "signature" && text.text === SenderOnly)
    val names         = sections.map(_.name)
    val models        = english.filter(model => model.name =!= LibrariesPart || names.contains(model.name))
    def withoutExample(texts: List[NamedText]): List[NamedText] =
      if (senderAsTyped) texts else texts.filterNot(_.name === SignatureExample)
    sameNames(file, "site", names, models.map(_.name)) *>
      sections.traverse_ { section =>
        val place = "site." + section.name
        ensure(
          file,
          place + "." + SignatureExample,
          senderAsTyped || !section.texts.exists(_.name === SignatureExample),
          s"is only for a language whose signature is $SenderOnly",
        ) *>
          models
            .find(_.name === section.name)
            .traverse_(model => sameAs(file, place, withoutExample(section.texts), withoutExample(model.texts)))
      }
  }

  private def matches(language: LanguageFile, english: LanguageFile): Checked[Unit] = {
    val file = language.code + Extension
    sameAs(file, "message", language.message, english.message) *>
      sameWords(file, language.message) *>
      language
        .parts
        .zip(english.parts)
        .traverse_ { case (part, model) => sameAs(file, part.name, part.texts, model.texts) } *>
      language.site.traverse_(sameSite(language, _, english.site.getOrElse(Nil)))
  }

  /** The alphabetical order of the English names. */
  private[languages] val byEnglishName: Ordering[LanguageFile] = {
    val collator = Collator.getInstance(Locale.ROOT)
    Ordering.fromLessThan[LanguageFile]((a, b) => collator.compare(a.englishName, b.englishName) < 0).orElseBy(_.code)
  }

  /** The languages in the files, English first and then in the order of their English names. A file is its name and its content. */
  def readAll(files: List[(String, String)]): Checked[NonEmptyList[LanguageFile]] =
    files.traverse { case (name, content) => read(name, content) }.andThen { languages =>
      val (found, others) = languages.partition(_.code === EnglishCode)
      found
        .find(_.site.isDefined)
        .fold(
          failed[NonEmptyList[LanguageFile]](EnglishCode + Extension, "site", "is missing")
        )(english =>
          (english :: others)
            .traverse_(matches(_, english))
            .as(NonEmptyList(english, others.sorted(using byEnglishName)))
        )
    }
}
