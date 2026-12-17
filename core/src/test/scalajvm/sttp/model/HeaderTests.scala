package sttp.model

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import sttp.model.headers.CacheDirective

import java.time.{Instant, LocalDateTime, ZoneId, ZonedDateTime}
import scala.concurrent.duration.DurationInt

class HeaderTests extends AnyFlatSpec with Matchers {
  val rfc1123DatetimeFormatted = "Wed, 08 Feb 2023 02:03:04 GMT"

  val rfc1123DatetimeToBeChecked: Instant = Instant.from {
    ZonedDateTime.of(LocalDateTime.of(2023, 2, 8, 2, 3, 4), ZoneId.of("Z"))
  }

  it should "return a string description of the header" in {
    Header.unsafeApply(HeaderNames.Authorization, "xyz").toString shouldBe "Authorization: xyz"
  }

  it should "validate status codes" in {
    Header.safeApply("Aut ho", "a bc") should matchPattern { case Left(_) => }
    Header.safeApply(HeaderNames.Authorization, "Я ЛЮБЛЮ БОРЩ") should matchPattern { case Left(_) => }
    Header.safeApply(HeaderNames.Authorization, " Я ЛЮБЛЮ БОРЩ") should matchPattern { case Left(_) => }
    Header.safeApply(HeaderNames.Authorization, " xy z") should matchPattern { case Left(_) => }
    Header.safeApply(HeaderNames.Authorization, "xy z\t") should matchPattern { case Left(_) => }
    Header.safeApply(HeaderNames.Authorization, "xy \n z") should matchPattern { case Left(_) => }
    Header.safeApply(HeaderNames.Authorization, " ") should matchPattern { case Left(_) => }
    Header.safeApply(HeaderNames.Authorization, "") should matchPattern { case Right(_) => }
    Header.safeApply(HeaderNames.Authorization, "xy z") should matchPattern { case Right(_) => }
    Header.safeApply(HeaderNames.Authorization, "x \t y  z") should matchPattern { case Right(_) => }
  }

  it should "not create a header with a name which isn't a token" in {
    Header.safeApply("", "a") should matchPattern { case Left(_) => }
    Header.safeApply("\u010d\u010a", "a") should matchPattern { case Left(_) => }
  }

  // \u017f (long s) is equal to s, ignoring case
  it should "have the same hash code for headers with names differing only in case" in {
    Header("\u017fet-cookie", "a") shouldBe Header("Set-Cookie", "a")
    Header("\u017fet-cookie", "a").hashCode shouldBe Header("Set-Cookie", "a").hashCode
  }

  it should "check if a header is sensitive ignoring case, as in Header.is" in {
    HeaderNames.isSensitive("\u017fet-cookie") shouldBe true
  }

  it should "throw exceptions on invalid headers" in {
    an[IllegalArgumentException] shouldBe thrownBy(Header.unsafeApply("Aut ho", "a bc"))
    an[IllegalArgumentException] shouldBe thrownBy(Header.unsafeApply(HeaderNames.Authorization, " xy z"))
  }

  it should "create unvalidated instances" in {
    Header("Aut ho", "a bc").toString shouldBe "Aut ho: a bc"
  }

  it should "return a safe string description of a sensitive header" in {
    val h = Header.authorization("bearer", "123")
    h.toString shouldBe "Authorization: bearer 123"
    h.toStringSafe() shouldBe "Authorization: ***"
  }

  it should "properly create a cache-control header" in {
    Header
      .cacheControl(CacheDirective.NoTransform, CacheDirective.Public, CacheDirective.SMaxage(10.seconds))
      .toString shouldBe "Cache-Control: no-transform, public, s-maxage=10"
  }

  it should "properly create an accept-query header" in {
    Header
      .acceptQuery(MediaType.ApplicationJson, MediaType.ApplicationXml)
      .toString shouldBe "Accept-Query: application/json, application/xml"
    Header.acceptQuery("application/jsonpath").toString shouldBe "Accept-Query: application/jsonpath"
  }

  "Instant" should "be formatted according to rfc1123-date1 with a leading zero for single-digit dates" in {
    Header.toHttpDateString(rfc1123DatetimeToBeChecked) shouldBe rfc1123DatetimeFormatted
  }

  "rfc1123-date1" should "be parsed correctly" in {
    Header.parseHttpDate(rfc1123DatetimeFormatted) shouldBe Right(rfc1123DatetimeToBeChecked)
  }

  "rfc850-2-digit-year-after-70" should "be parsed as 19xx" in {
    Header.parseHttpDate("Sun, 08-Feb-70 02:03:04 GMT") shouldBe Right(
      Instant.from {
        ZonedDateTime.of(LocalDateTime.of(1970, 2, 8, 2, 3, 4), ZoneId.of("Z"))
      }
    )
  }

  "rfc850-2-digit-year-before-69" should "be parsed as 20xx" in {
    Header.parseHttpDate("Fri, 08-Feb-69 02:03:04 GMT") shouldBe Right(
      Instant.from {
        ZonedDateTime.of(LocalDateTime.of(2069, 2, 8, 2, 3, 4), ZoneId.of("Z"))
      }
    )
  }

  "rfc850-4-digit-year" should "be parsed correctly" in {
    Header.parseHttpDate("Wed, 08-Feb-2023 02:03:04 GMT") shouldBe Right(
      Instant.from {
        ZonedDateTime.of(LocalDateTime.of(2023, 2, 8, 2, 3, 4), ZoneId.of("Z"))
      }
    )
  }
}
