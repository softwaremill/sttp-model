package sttp.model

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.prop.TableDrivenPropertyChecks
import sttp.model.ContentTypeRange.{AnyRange, EmptyParameters}

import scala.collection.immutable.Seq

class MediaTypeTests extends AnyFlatSpec with Matchers with TableDrivenPropertyChecks {
  private val TokenError = "must be non-empty and contain only ASCII letters, digits or any of: !#$%&'*+-.^_`|~"

  val parseMediaTypeData = List(
    "text/html" -> Right(MediaType.unsafeApply("text", "html")),
    "text/html; charset=UTF-8" -> Right(MediaType.unsafeApply("text", "html", Some("UTF-8"))),
    "text/plain;a=1;b=2;charset=utf-8;c=3" -> Right(
      MediaType.unsafeApply("text", "plain", Some("utf-8"), Map("a" -> "1", "b" -> "2", "c" -> "3"))
    ),
    "text/html;" -> Right(MediaType.unsafeApply("text", "html")),
    "multipart/form-data" -> Right(MediaType.unsafeApply("multipart", "form-data")),
    "application/atom+xml" -> Right(MediaType.unsafeApply("application", "atom+xml")),
    "te<t/plain" -> Left(s"""Main type $TokenError for: "te<t/plain""""),
    "text/plain; a=1; b=" -> Left("""Parameter is not formatted correctly: "b=" for: "text/plain; a=1; b=""""),
    "text/plain;a=1;b=2;charset=utf-8;b=5" -> Left(
      """Multiple "b" defined: "2" and: "5" for: "text/plain;a=1;b=2;charset=utf-8;b=5""""
    ),
    "text/plain;a=1;b=2;charset=utf-8;charset=iso-8859-1" -> Left(
      """Multiple "charset" defined: "utf-8" and: "iso-8859-1" for: "text/plain;a=1;b=2;charset=utf-8;charset=iso-8859-1""""
    ),
    "text/plain; charset=utf-8; CHARSET=latin1" -> Left(
      """Multiple "CHARSET" defined: "utf-8" and: "latin1" for: "text/plain; charset=utf-8; CHARSET=latin1""""
    ),
    "text/plain; charset=\"a b\"" -> Left(
      """Charset must be non-empty and contain only ASCII letters, digits or any of: !#$%&'*+-.^_`|~ for: "text/plain; charset="a b"""""
    ),
    "text/{x}" -> Left(s"""Sub type $TokenError for: "text/{x}""""),
    "text/plain; a=\"x\ty\u0080\u00ff\"" -> Right(MediaType("text", "plain", None, Map("a" -> "x\ty\u0080\u00ff"))),
    "text/plain; a=\"x\u007f\"" -> Left(
      "Parameter is not formatted correctly: \"; a=\"x\u007f\"\" for: \"text/plain; a=\"x\u007f\"\""
    ),
    "text/plain; a=\"x\\\\y\"" -> Right(MediaType("text", "plain", None, Map("a" -> "x\\y"))),
    "text/plain; a=\"\"" -> Right(MediaType("text", "plain", None, Map("a" -> ""))),
    "text/plain; a{b=1" -> Left("""Parameter is not formatted correctly: "; a{b=1" for: "text/plain; a{b=1""""),
    "text/plain; char\u017fet=utf-8" -> Left(
      "Parameter is not formatted correctly: \"; char\u017fet=utf-8\" for: \"text/plain; char\u017fet=utf-8\""
    ),
    "text/plain; a={1}" -> Left("""Parameter is not formatted correctly: "; a={1}" for: "text/plain; a={1}""""),
    "text/plain; a=\"x\"y" -> Left("""Parameter is not formatted correctly: "y" for: "text/plain; a="x"y""""),
    "text/plain; a=\"x" -> Left("""Parameter is not formatted correctly: "; a="x" for: "text/plain; a="x""""),
    "text/plain; a=\"x\\" -> Left("""Parameter is not formatted correctly: "; a="x\" for: "text/plain; a="x\""""),
    "text/plain; a=\"x\\\r\"" -> Left(
      "Parameter is not formatted correctly: \"; a=\"x\\\r\"\" for: \"text/plain; a=\"x\\\r\"\""
    )
  )

  for ((mediaTypeValue, expectedResult) <- parseMediaTypeData) {
    it should s"parse or error: $mediaTypeValue" in {
      MediaType.parse(mediaTypeValue) shouldBe expectedResult
    }
  }

  val serializeMediaTypeData = List(
    MediaType.unsafeApply("text", "html") -> "text/html",
    MediaType.unsafeApply("text", "html", Some("utf-8")) -> "text/html; charset=utf-8",
    MediaType.unsafeApply("multipart", "form-data") -> "multipart/form-data",
    MediaType.unsafeApply("application", "atom+xml") -> "application/atom+xml",
    MediaType.unsafeApply("text", "html", Some("utf-8"), Map("a" -> "1")) -> "text/html; charset=utf-8; a=1",
    MediaType("text", "plain", Some("a b")) -> "text/plain; charset=\"a b\"",
    MediaType.unsafeApply("text", "plain", None, Map("a" -> "x\\y")) -> "text/plain; a=\"x\\\\y\"",
    MediaType.unsafeApply("text", "plain", None, Map("a" -> "")) -> "text/plain; a=\"\""
  )

  for ((mediaType, expectedResult) <- serializeMediaTypeData) {
    it should s"serialize $mediaType to $expectedResult" in {
      mediaType.toString shouldBe expectedResult
    }
  }

  // \u017f (long s) is equal to s, ignoring case
  it should "have the same hash code for media types differing only in case" in {
    MediaType("text", "\u017f") shouldBe MediaType("text", "S")
    MediaType("text", "\u017f").hashCode shouldBe MediaType("text", "S").hashCode
  }

  it should "match a range with parameters ignoring case" in {
    MediaType("text", "html", None, Map("a" -> "\u017f"))
      .matches(ContentTypeRange("text", "html", "*", Map("a" -> "S"))) shouldBe true
  }

  it should "ignore the q parameter in a range ignoring case" in {
    MediaType.TextHtml.matches(ContentTypeRange("text", "html", "*", Map("Q" -> "0.5"))) shouldBe true
  }

  it should "validate media types" in {
    MediaType.safeApply("text", "p=lain") should matchPattern { case Left(_) => }
    MediaType.safeApply("text", "plain", Some("UTF=8")) should matchPattern { case Left(_) => }
    MediaType.safeApply("text", "plain") shouldBe Right(MediaType.TextPlain)
    MediaType.safeApply("text", "plain", None, Map("a" -> "1\r\n")) should matchPattern { case Left(_) => }
    MediaType.safeApply("text", "plain", None, Map("a" -> "\u0100")) should matchPattern { case Left(_) => }
  }

  it should "not create a media type with an invalid parameter name" in {
    MediaType.safeApply("text", "plain", None, Map("a;b" -> "1")) should matchPattern { case Left(_) => }
    MediaType.safeApply("text", "plain", None, Map("a\r\nb" -> "1")) should matchPattern { case Left(_) => }
    MediaType.safeApply("text", "plain", None, Map("\u010d\u010a" -> "1")) should matchPattern { case Left(_) => }
    MediaType.safeApply("text", "plain", None, Map("" -> "1")) should matchPattern { case Left(_) => }
  }

  it should "not create a media type with parameter names which differ only in case" in {
    MediaType.safeApply("text", "plain", None, Map("a" -> "1", "A" -> "2")) shouldBe
      Left("Multiple parameters with the same name, ignoring case: a, A")
  }

  it should "not create a media type with a charset parameter" in {
    MediaType.safeApply("text", "plain", Some("utf-8"), Map("CHARSET" -> "latin1")) shouldBe
      Left("The charset must be set using the charset argument, not as a parameter: CHARSET")
    MediaType.safeApply("text", "plain", None, Map("Charset" -> "a b")) shouldBe
      Left("The charset must be set using the charset argument, not as a parameter: Charset")
  }

  it should "not create a media type with a non-ASCII or empty type or charset" in {
    MediaType.safeApply("t\u00e9xt", "plain") should matchPattern { case Left(_) => }
    MediaType.safeApply("text", "") should matchPattern { case Left(_) => }
    MediaType.safeApply("text", "plain", Some("\u0085")) should matchPattern { case Left(_) => }
  }

  it should "not parse a media type with control characters in a quoted parameter value" in {
    MediaType.parse("text/plain; a=\"x\r\nInjected: y\"") should matchPattern { case Left(_) => }
  }

  it should "quote a parsed parameter value which is not a token when serializing" in {
    MediaType.parse("text/plain; a=\"b; c=d\"").map(_.toString) shouldBe Right("text/plain; a=\"b; c=d\"")
  }

  it should "quote a parameter value which is not a token when serializing" in {
    MediaType.safeApply("text", "plain", None, Map("a" -> "{1}", "b" -> "x\"y")).map(_.toString) shouldBe
      Right("text/plain; a=\"{1}\"; b=\"x\\\"y\"")
  }

  it should "parse a quoted parameter value with an escaped character" in {
    MediaType.parse("text/plain; a=\"x\\\"y\"").map(_.otherParameters) shouldBe Right(Map("a" -> "x\"y"))
  }

  it should "parse a quoted token value and serialize it unquoted" in {
    MediaType.parse("text/plain; charset=\"utf-8\"").map(_.toString) shouldBe Right("text/plain; charset=utf-8")
  }

  // guards against reading quoted-strings with a regex, which might overflow the stack for long values
  it should "parse a long quoted parameter value with escaped characters" in {
    val v = "x\\\"" * 40000
    MediaType.parse(s"""text/plain; a="$v"""").map(_.otherParameters) shouldBe Right(Map("a" -> "x\"" * 40000))
  }

  it should "parse a quoted parameter value with an escaped non-ASCII character" in {
    MediaType.parse("text/plain; a=\"x\\\u0085y\"").map(_.otherParameters) shouldBe Right(Map("a" -> "x\u0085y"))
  }

  it should "parse the charset parameter ignoring case" in {
    MediaType.parse("text/plain; Charset=utf-8").map(_.charset) shouldBe Right(Some("utf-8"))
  }

  it should "throw exceptions on invalid media types" in {
    an[IllegalArgumentException] shouldBe thrownBy(MediaType.unsafeApply("te=xt", "plain"))
  }

  it should "have a regular toString" in {
    val mt = MediaType.ApplicationGzip
    mt.toString shouldBe "application/gzip"
    mt.toString() shouldBe "application/gzip"
  }

  private val matchCases = Table(
    ("media type", "content type range", "matches"),
    // simple matching
    (MediaType.ApplicationJson, AnyRange, true),
    (MediaType("*", "html"), ContentTypeRange("*", "json", "*", EmptyParameters), true),
    (MediaType("text", "*"), ContentTypeRange("text", "*", "*", EmptyParameters), true),
    (MediaType.ApplicationJson, ContentTypeRange("application", "*", "*", EmptyParameters), true),
    (MediaType.ApplicationJson, ContentTypeRange("application", "json", "*", EmptyParameters), true),
    // the q parameter in the range should be ignored
    (MediaType.ApplicationJson, ContentTypeRange("application", "json", "*", Map("q" -> "0.5")), true),
    (
      MediaType.ApplicationJson.copy(otherParameters = Map("a" -> "1")),
      ContentTypeRange("application", "json", "*", Map("q" -> "0.5")),
      true
    ),
    // range defines parameters, but they are not equal (ignoring case)
    (MediaType.ApplicationJson, ContentTypeRange("application", "json", "*", Map("a" -> "1")), false),
    (
      MediaType.ApplicationJson.copy(otherParameters = Map("a" -> "1")),
      ContentTypeRange("application", "json", "*", Map("A" -> "1", "b" -> "2")),
      false
    ),
    (
      MediaType.ApplicationJson.copy(otherParameters = Map("a" -> "1", "b" -> "2")),
      ContentTypeRange("application", "json", "*", Map("A" -> "1")),
      false
    ),
    // range defines parameters, and they match (ignoring case and q)
    (
      MediaType.ApplicationJson.copy(otherParameters = Map("a" -> "truE")),
      ContentTypeRange("application", "json", "*", Map("A" -> "TrUe")),
      true
    ),
    (
      MediaType.ApplicationJson.copy(otherParameters = Map("a" -> "1", "b" -> "2")),
      ContentTypeRange("application", "json", "*", Map("B" -> "2", "A" -> "1")),
      true
    ),
    (
      MediaType.ApplicationJson.copy(otherParameters = Map("a" -> "1")),
      ContentTypeRange("application", "json", "*", Map("A" -> "1", "q" -> "0.5")),
      true
    ),
    // range defined parameters, names match, but different values
    (
      MediaType.ApplicationJson.copy(otherParameters = Map("a" -> "1")),
      ContentTypeRange("application", "json", "*", Map("b" -> "2")),
      false
    ),
    // wildcard ranges don't check parameters
    (
      MediaType.ApplicationJson.copy(otherParameters = Map("a" -> "1")),
      AnyRange,
      true
    ),
    (
      MediaType.ApplicationJson.copy(otherParameters = Map("a" -> "1")),
      ContentTypeRange("application", "*", "*", EmptyParameters),
      true
    ),
    // charset tests
    (MediaType.ApplicationJson.charset("utf-8"), ContentTypeRange("*", "*", "utf-16", EmptyParameters), false),
    (MediaType("*", "html").charset("utf-8"), ContentTypeRange("*", "json", "utf-16", EmptyParameters), false),
    (MediaType("text", "*").charset("utf-8"), ContentTypeRange("text", "*", "utf-16", EmptyParameters), false),
    (
      MediaType.ApplicationJson.charset("utf-8"),
      ContentTypeRange("application", "*", "utf-16", EmptyParameters),
      false
    ),
    (
      MediaType.ApplicationJson.charset("utf-8"),
      ContentTypeRange("application", "json", "utf-16", EmptyParameters),
      false
    ),
    (MediaType.ApplicationJson.charset("utf-8"), ContentTypeRange("application", "json", "*", EmptyParameters), true),
    (MediaType.ApplicationOctetStream, ContentTypeRange("*", "*", "utf-8", EmptyParameters), true)
  )

  forAll(matchCases) { (mt, range, matches) =>
    it should s"check match of $mt to $range" in {
      mt.matches(range) shouldBe matches
    }
  }

  private val bestMatchCases = Table(
    ("ranges", "best match"),
    (Seq(AnyRange), Some(MediaType.ApplicationJson.charset("utf-8"))),
    (
      Seq(ContentTypeRange("application", "json", "*", EmptyParameters)),
      Some(MediaType.ApplicationJson.charset("utf-8"))
    ),
    (
      Seq(ContentTypeRange("application", "xml", "*", EmptyParameters)),
      Some(MediaType.ApplicationXml.charset("utf-8"))
    ),
    (
      Seq(
        ContentTypeRange("application", "xml", "*", EmptyParameters),
        ContentTypeRange("application", "json", "*", EmptyParameters)
      ),
      Some(MediaType.ApplicationXml.charset("utf-8"))
    ),
    (
      Seq(
        ContentTypeRange("application", "json", "*", EmptyParameters),
        ContentTypeRange("application", "xml", "*", EmptyParameters)
      ),
      Some(MediaType.ApplicationJson.charset("utf-8"))
    ),
    (
      Seq(
        ContentTypeRange("application", "xml", "*", EmptyParameters),
        ContentTypeRange("application", "json", "*", EmptyParameters),
        ContentTypeRange("text", "html", "*", EmptyParameters)
      ),
      Some(MediaType.ApplicationXml.charset("utf-8"))
    ),
    (
      Seq(
        ContentTypeRange("text", "*", "*", EmptyParameters),
        ContentTypeRange("application", "*", "*", EmptyParameters)
      ),
      Some(MediaType.TextHtml.charset("utf-8"))
    ),
    (
      Seq(ContentTypeRange("*", "*", "iso-8859-1", EmptyParameters)),
      Some(MediaType.TextHtml.charset("iso-8859-1"))
    ),
    (
      Seq(
        ContentTypeRange("text", "html", "iso-8859-1", EmptyParameters),
        ContentTypeRange("text", "html", "utf-8", EmptyParameters)
      ),
      Some(MediaType.TextHtml.charset("iso-8859-1"))
    ),
    (
      Seq(ContentTypeRange("text", "csv", "*", EmptyParameters)),
      None
    ),
    (
      Seq(ContentTypeRange("text", "html", "utf-16", EmptyParameters)),
      None
    )
  )

  private val mediaTypesToBestMatch = Seq(
    MediaType.ApplicationJson.charset("utf-8"),
    MediaType.ApplicationXml.charset("utf-8"),
    MediaType.TextHtml.charset("utf-8"),
    MediaType.TextHtml.charset("iso-8859-1")
  )

  forAll(bestMatchCases) { (ranges, bestMatch) =>
    it should s"select $bestMatch for ranges $ranges" in {
      MediaType.bestMatch(mediaTypesToBestMatch, ranges) shouldBe bestMatch
    }
  }

  it should "be case-insensitive when comparing instances" in {
    MediaType.TextPlain.equals(MediaType.TextPlain) shouldBe true
    MediaType.TextPlain.equals(MediaType.TextPlain.copy(mainType = "TEXT")) shouldBe true
    MediaType.TextPlain.equals(MediaType.TextPlain.copy(subType = "PLAIN")) shouldBe true

    MediaType.TextPlain.equals(MediaType.TextPlainUtf8) shouldBe false
    MediaType.TextPlain.equals(MediaType.TextHtml) shouldBe false
  }

  it should "compare if media types are equal ignoring parameters" in {
    MediaType.TextPlain.equalsIgnoreParameters(MediaType.TextPlain) shouldBe true
    MediaType.TextPlain.equalsIgnoreParameters(MediaType.TextPlainUtf8) shouldBe true
    MediaType.TextPlainUtf8.equalsIgnoreParameters(MediaType.TextPlain) shouldBe true

    MediaType.TextPlain.equalsIgnoreParameters(MediaType.TextHtml) shouldBe false
  }
}
