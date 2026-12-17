package sttp.model.headers

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.prop.TableDrivenPropertyChecks
import sttp.model.ContentTypeRange.{AnyRange, EmptyParameters}
import sttp.model.{ContentTypeRange, Header, HeaderNames}

import scala.collection.immutable.Seq

class AcceptsTest extends AnyFlatSpec with Matchers with TableDrivenPropertyChecks {

  private val acceptsCases = Table(
    ("Accept", "Accept-Charset", "result"),
    ("application/json", "*", Seq(ContentTypeRange("application", "json", "*", EmptyParameters))),
    ("application/json;q=.8", "*", Seq(ContentTypeRange("application", "json", "*", Map("q" -> ".8")))),
    ("application/json;q=.88", "*", Seq(ContentTypeRange("application", "json", "*", Map("q" -> ".88")))),
    ("application/json;q=.888", "*", Seq(ContentTypeRange("application", "json", "*", Map("q" -> ".888")))),
    ("application/json", "utf-8", Seq(ContentTypeRange("application", "json", "utf-8", EmptyParameters))),
    ("application/json", "utf-8;a=1;b=2;c=3", Seq(ContentTypeRange("application", "json", "utf-8", EmptyParameters))),
    (
      "text/plain",
      "utf-8, iso-8559-1",
      Seq(
        ContentTypeRange("text", "plain", "utf-8", EmptyParameters),
        ContentTypeRange("text", "plain", "iso-8559-1", EmptyParameters)
      )
    ),
    (
      "text/plain",
      "utf-8;q=0.99, iso-8559-1",
      Seq(
        ContentTypeRange("text", "plain", "iso-8559-1", EmptyParameters),
        ContentTypeRange("text", "plain", "utf-8", EmptyParameters)
      )
    ),
    (
      "text/plain",
      "utf-8;q=0.55, iso-8559-1;q=0.66, utf-16;q=0.77",
      Seq(
        ContentTypeRange("text", "plain", "utf-16", EmptyParameters),
        ContentTypeRange("text", "plain", "iso-8559-1", EmptyParameters),
        ContentTypeRange("text", "plain", "utf-8", EmptyParameters)
      )
    ),
    (
      "text/csv, text/plain",
      "utf-8, utf-16;q=0.5",
      Seq(
        ContentTypeRange("text", "csv", "utf-8", EmptyParameters),
        ContentTypeRange("text", "plain", "utf-8", EmptyParameters),
        ContentTypeRange("text", "csv", "utf-16", EmptyParameters),
        ContentTypeRange("text", "plain", "utf-16", EmptyParameters)
      )
    ),
    (
      "text/csv, text/plain;q=0.1",
      "utf-8, utf-16;q=0.5",
      Seq(
        ContentTypeRange("text", "csv", "utf-8", EmptyParameters),
        ContentTypeRange("text", "csv", "utf-16", EmptyParameters),
        ContentTypeRange("text", "plain", "utf-8", Map("q" -> "0.1")),
        ContentTypeRange("text", "plain", "utf-16", Map("q" -> "0.1"))
      )
    ),
    (
      "text/*, application/json;q=0.9",
      "utf-8",
      Seq(
        ContentTypeRange("text", "*", "utf-8", EmptyParameters),
        ContentTypeRange("application", "json", "utf-8", Map("q" -> "0.9"))
      )
    ),
    (
      "*/*",
      "*",
      Seq(AnyRange)
    ),
    (
      "text/plain;q=1.000",
      "*",
      Seq(ContentTypeRange("text", "plain", "*", Map("q" -> "1.000")))
    ),
    (
      "text/html, image/gif, image/jpeg, *; q=.2, */*; q=.2",
      "*",
      Seq(
        ContentTypeRange("text", "html", "*", EmptyParameters),
        ContentTypeRange("image", "gif", "*", EmptyParameters),
        ContentTypeRange("image", "jpeg", "*", EmptyParameters),
        ContentTypeRange("*", "*", "*", Map("q" -> ".2")),
        ContentTypeRange("*", "*", "*", Map("q" -> ".2"))
      )
    )
  )

  private val otherHeaders = Seq(
    Header(HeaderNames.Authorization, "value"),
    Header(HeaderNames.ContentDisposition, "value"),
    Header(HeaderNames.Connection, "value")
  )

  forAll(acceptsCases) { (accept, acceptCharset, result) =>
    it should s"parse Accept: $accept Accept-Charset: $acceptCharset" in {
      val headers =
        otherHeaders ++ Seq(Header(HeaderNames.Accept, accept), Header(HeaderNames.AcceptCharset, acceptCharset))
      Accepts.unsafeParse(headers) shouldBe result
      Accepts.parse(headers) shouldBe Right(result)
    }
  }

  it should "parse to any when no accept headers" in {
    Accepts.unsafeParse(otherHeaders) shouldBe Seq(AnyRange)
  }

  it should "parse when only Accept-Charset specified" in {
    Accepts.unsafeParse(otherHeaders ++ Seq(Header(HeaderNames.AcceptCharset, "utf-16;q=0.5, utf-8"))) shouldBe Seq(
      ContentTypeRange("*", "*", "utf-8", EmptyParameters),
      ContentTypeRange("*", "*", "utf-16", EmptyParameters)
    )
  }

  it should "parse when only Accept specified" in {
    Accepts.unsafeParse(otherHeaders ++ Seq(Header(HeaderNames.Accept, "text/csv;q=0.1, text/plain"))) shouldBe Seq(
      ContentTypeRange("text", "plain", "*", EmptyParameters),
      ContentTypeRange("text", "csv", "*", Map("q" -> "0.1"))
    )
  }

  it should "return errors when invalid accept headers" in {
    val invalidAccept = Header(HeaderNames.Accept, "text/html;=q=1")
    Accepts.parse(Seq(invalidAccept)) shouldBe Left(
      """Parameter is not formatted correctly: "=q=1" for: "text/html;=q=1""""
    )

    val invalidAcceptCharset = Header(HeaderNames.AcceptCharset, "utf-8;=a=1")
    Accepts.parse(Seq(invalidAcceptCharset)) shouldBe Left(
      """Parameter is not formatted correctly: "=a=1" for: "utf-8;=a=1""""
    )

    Accepts.parse(Seq(invalidAccept, invalidAcceptCharset)) shouldBe Left(
      """Parameter is not formatted correctly: "=q=1" for: "text/html;=q=1"
        |Parameter is not formatted correctly: "=a=1" for: "utf-8;=a=1"""".stripMargin
    )

    val invalidAcceptCharset2 = Header(HeaderNames.AcceptCharset, "@@@")
    Accepts.parse(Seq(invalidAcceptCharset2)) shouldBe Left(
      s"""Charset must be non-empty and contain only ASCII letters, digits or any of: !#$$%&'*+-.^_`|~ for: "@@@""""
    )

    val invalidAcceptCharset3 = Header(HeaderNames.AcceptCharset, "utf-8;q=XXX")
    Accepts.parse(Seq(invalidAcceptCharset3)) shouldBe Left(
      """q must be numeric value between <0, 1> with up to 3 decimal points, provided "XXX""""
    )
  }

  it should "return error for invalid q" in {
    val errorMsg =
      (q: String) => s"""q must be numeric value between <0, 1> with up to 3 decimal points, provided "$q""""

    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/html;q=xxx"))) shouldBe Left(errorMsg("xxx"))
    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/html;q=."))) shouldBe Left(errorMsg("."))
    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/html;q=.1234"))) shouldBe Left(errorMsg(".1234"))
    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/html;q=1.123"))) shouldBe Left(errorMsg("1.123"))
    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/html;q=1."))) shouldBe Left(errorMsg("1."))
    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/html;q=123"))) shouldBe Left(errorMsg("123"))
    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/html;q=0.1234"))) shouldBe Left(errorMsg("0.1234"))
    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/html;q=1.0000"))) shouldBe Left(errorMsg("1.0000"))
  }

  it should "quote parameter values which are not tokens when serializing parsed ranges" in {
    Accepts.unsafeParse(Seq(Header(HeaderNames.Accept, "text/plain; a=\"b; c=d\""))).map(_.toString) shouldBe
      Seq("text/plain; a=\"b; c=d\"")
  }

  it should "not parse parameter values with CR or LF" in {
    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/plain; a=\"x\r\ny\""))) shouldBe Left(
      "Parameter is not formatted correctly: \"; a=\"x\r\ny\"\" for: \"text/plain; a=\"x\r\ny\"\""
    )
  }

  for (charset <- List("\u00e9", "\u212Aoi8-r")) {
    it should s"not parse a charset which isn't a token: $charset" in {
      Accepts.parse(Seq(Header(HeaderNames.AcceptCharset, s"utf-8, $charset"))) shouldBe Left(
        s"""Charset must be non-empty and contain only ASCII letters, digits or any of: !#$$%&'*+-.^_`|~ for: "$charset""""
      )
    }
  }

  it should "not parse a charset parameter with a name which isn't a token" in {
    Accepts.parse(Seq(Header(HeaderNames.AcceptCharset, "utf-8; a@b=1"))) shouldBe Left(
      """Parameter is not formatted correctly: "; a@b=1" for: "utf-8; a@b=1""""
    )
  }

  it should "read the q parameter ignoring case" in {
    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/html;Q=0.5, text/plain"))) shouldBe Right(
      Seq(
        ContentTypeRange("text", "plain", "*", EmptyParameters),
        ContentTypeRange("text", "html", "*", Map("Q" -> "0.5"))
      )
    )
  }

  it should "not parse parameters with the same name in a different case" in {
    Accepts.parse(Seq(Header(HeaderNames.Accept, "text/html;q=0.5;Q=0.3"))) shouldBe Left(
      """Multiple "Q" defined: "0.5" and: "0.3" for: "text/html;q=0.5;Q=0.3""""
    )
  }

  private def acceptHeaders(mediaTypes: Int, charsets: Int): Seq[Header] = Seq(
    Header(HeaderNames.Accept, List.fill(mediaTypes)("a/b").mkString(",")),
    Header(HeaderNames.AcceptCharset, List.fill(charsets)("c").mkString(","))
  )

  it should "parse up to 4096 combinations of media types and charsets" in {
    Accepts.parse(acceptHeaders(64, 64)).map(_.size) shouldBe Right(4096)
  }

  it should "not parse more than 4096 combinations of media types and charsets" in {
    val expectedError =
      "Too many combinations of Accept and Accept-Charset entries: 65 * 64, the maximum is 4096"
    Accepts.parse(acceptHeaders(65, 64)) shouldBe Left(expectedError)
    the[IllegalArgumentException] thrownBy Accepts.unsafeParse(acceptHeaders(65, 64)) should have message expectedError
  }
}
