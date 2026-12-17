package sttp.model.headers

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.{ZoneId, ZonedDateTime}

class CookieTest extends AnyFlatSpec with Matchers {
  val parseCookieData = List(
    "user_id=5; Expires=Fri, 05 Oct 2018 14:28:00 GMT; Secure; HttpOnly" -> Right(
      CookieWithMeta.unsafeApply(
        "user_id",
        "5",
        Some(ZonedDateTime.of(2018, 10, 5, 14, 28, 0, 0, ZoneId.of("GMT")).toInstant),
        secure = true,
        httpOnly = true
      )
    ),
    """_myapp_session={"user_id": "5"}""" -> Right(
      CookieWithMeta.unsafeApply("_myapp_session", """{"user_id": "5"}""")
    ),
    "x=y; Max-Age=123; Domain=example.com; Path=/x/z/y" -> Right(
      CookieWithMeta.unsafeApply("x", "y", maxAge = Some(123), domain = Some("example.com"), path = Some("/x/z/y"))
    ),
    "" -> Left("Cookie name must be non-empty and contain only ASCII letters, digits or any of: !#$%&'*+-.^_`|~"),
    "x=y; Max-Age=z" -> Left("Max-Age cookie directive is not a number: z"),
    // #8: day name doesn't match actual value
    "x=y; Expires=Thu, 01-Jan-2114 00:00:10 GMT" -> Right(
      CookieWithMeta.unsafeApply(
        "x",
        "y",
        Some(ZonedDateTime.of(2114, 1, 1, 0, 0, 10, 0, ZoneId.of("GMT")).toInstant)
      )
    ),
    "x=y; Expires=Mon, 27-Jan-2020 16:10:25 GMT" -> Right(
      CookieWithMeta.unsafeApply(
        "x",
        "y",
        Some(ZonedDateTime.of(2020, 1, 27, 16, 10, 25, 0, ZoneId.of("GMT")).toInstant)
      )
    ),
    "x=y; Version=1; Something-Else" -> Right(
      CookieWithMeta.unsafeApply(
        "x",
        "y",
        otherDirectives = Map(
          "Version" -> Some("1"),
          "Something-Else" -> None
        )
      )
    ),
    "x=y; Path=/; " -> Right(CookieWithMeta.unsafeApply("x", "y", path = Some("/"))),
    "x=y;; Secure" -> Right(CookieWithMeta.unsafeApply("x", "y", secure = true)),
    "x=y; a=b c=/d,e" -> Right(
      CookieWithMeta.unsafeApply("x", "y", otherDirectives = Map("a" -> Some("b c=/d,e")))
    ),
    "x=y; SameSite= Strict" -> Right(
      CookieWithMeta.unsafeApply(
        "x",
        "y",
        sameSite = Some(Cookie.SameSite.Strict)
      )
    )
  )

  for ((cookieHeaderValue, expectedResult) <- parseCookieData) {
    it should s"parse or error: $cookieHeaderValue" in {
      CookieWithMeta.parse(cookieHeaderValue) shouldBe expectedResult
    }
  }

  val serializeCookieData = List(
    CookieWithMeta
      .unsafeApply(
        "x",
        "y",
        maxAge = Some(123),
        domain = Some("example.com"),
        path = Some("/x/z/y")
      ) -> "x=y; Max-Age=123; Domain=example.com; Path=/x/z/y",
    CookieWithMeta.unsafeApply("x", """"a"""") -> """x="a"""",
    CookieWithMeta.unsafeApply(
      "user_id",
      "5",
      Some(ZonedDateTime.of(2018, 10, 5, 14, 28, 0, 0, ZoneId.of("GMT")).toInstant),
      secure = true,
      httpOnly = true,
      sameSite = Some(Cookie.SameSite.Strict)
    ) -> "user_id=5; Expires=Fri, 05 Oct 2018 14:28:00 GMT; Secure; HttpOnly; SameSite=Strict",
    CookieWithMeta.unsafeApply(
      "x",
      "y",
      otherDirectives = Map(
        "Version" -> Some("1"),
        "Something-Else" -> None
      )
    ) -> "x=y; Version=1; Something-Else"
  )

  for ((cookie, expectedResult) <- serializeCookieData) {
    it should s"serialize: $cookie" in {
      cookie.toString shouldBe expectedResult
    }
  }

  it should "parse single cookie pair" in {
    Cookie.parse("x=y") shouldBe Right(List(Cookie("x", "y")))
  }

  it should "parse multiple cookie pairs" in {
    Cookie.parse("x=y; a=b; c; z=10") shouldBe Right(
      List(
        Cookie("x", "y"),
        Cookie("a", "b"),
        Cookie("c", ""),
        Cookie("z", "10")
      )
    )
  }

  it should "serialize cookie pair" in {
    Cookie.unsafeApply("x", "y").toString shouldBe "x=y"
  }

  it should "create a cookie with meta" in {
    CookieWithMeta("a", "b").value shouldBe "b"
    CookieWithMeta("a", CookieValueWithMeta.unsafeApply("b")).value shouldBe "b"
  }

  it should "not create a cookie containing control characters" in {
    Cookie.parse("x=y\ra=b") shouldBe Left("Cookie value can not contain control characters")
  }

  for (name <- List("", "\u010d\u010a", "\u00e9")) {
    it should s"not create a cookie or a cookie directive with a non-token name: $name" in {
      Cookie.safeApply(name, "y").isLeft shouldBe true
      CookieWithMeta.safeApply(name, "y").isLeft shouldBe true
      CookieValueWithMeta.safeApply("y", otherDirectives = Map(name -> None)).isLeft shouldBe true
    }
  }

  it should "create a cookie and a cookie directive with a name using all token characters" in {
    val name = "aZ09!#$%&'*+-.^_`|~"
    Cookie.safeApply(name, "y").isRight shouldBe true
    CookieValueWithMeta.safeApply("y", otherDirectives = Map(name -> None)).isRight shouldBe true
  }

  it should "skip empty cookie pairs when parsing" in {
    Cookie.parse("x=y;; a=b; ") shouldBe Right(List(Cookie("x", "y"), Cookie("a", "b")))
  }

  it should "not create a cookie with a value containing ;" in {
    Cookie.safeApply("x", "y; a=b").isLeft shouldBe true
  }

  it should "not create a cookie with meta with a value containing ;" in {
    CookieWithMeta
      .safeApply("session", "x; Domain=attacker.example.net; Path=/; SameSite=None", secure = true, httpOnly = true)
      .isLeft shouldBe true
  }

  for (
    (label, otherDirectives) <- List(
      "name with ;" -> Map("a;b" -> None),
      "name with CR/LF" -> Map("a\r\nb" -> None),
      "name with =" -> Map("Domain=attacker.example.net" -> None),
      "value with ;" -> Map("a" -> Some("b; Domain=attacker.example.net")),
      "value with CR/LF" -> Map("a" -> Some("b\r\nSet-Cookie: x=y"))
    )
  ) {
    it should s"not create a cookie with meta with an other directive $label" in {
      CookieWithMeta.safeApply("x", "y", otherDirectives = otherDirectives).isLeft shouldBe true
    }
  }

  for (
    (label, header) <- List(
      "a name with a separator" -> "a b=c",
      "a value with CR/LF" -> "x=a\r\nb",
      "a domain with CR/LF" -> "x=y; Domain=a\r\nb",
      "a path with CR/LF" -> "x=y; Path=/a\r\nb",
      "an other directive name with a separator" -> "x=y; a b=c",
      "an other directive name with CR/LF" -> "x=y; a\r\nb=c",
      "an other directive value with CR/LF" -> "x=y; a=b\r\nc"
    )
  ) {
    it should s"not parse a cookie with meta with $label" in {
      CookieWithMeta.parse(header).isLeft shouldBe true
    }
  }
}
