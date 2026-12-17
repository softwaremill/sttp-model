package sttp.model

import sttp.model.ContentTypeRange.Wildcard
import sttp.model.internal.{CaseConversion, Patterns, Rfc9110}
import sttp.model.internal.Validate._

import java.nio.charset.Charset

case class MediaType(
    mainType: String,
    subType: String,
    charset: Option[String] = None,
    otherParameters: Map[String, String] = Map.empty
) {
  def charset(c: Charset): MediaType = charset(c.name())

  def charset(c: String): MediaType = copy(charset = Some(c))

  def noCharset: MediaType = copy(charset = None)

  /** Checks if this media type matches the given content type range:
    *
    *   - the main and sub types must match, unless they are wildcards in the range
    *   - if it is defined in the media type, the charset must match, unless it's a wildcard
    *   - if the range defines any other parameters, other than the `q` value, they must be present in the media type
    *     (ignoring case)
    */
  def matches(range: ContentTypeRange): Boolean =
    range != null &&
      (range.mainType == Wildcard || mainType.equalsIgnoreCase(range.mainType) &&
        (range.subType == Wildcard || subType.equalsIgnoreCase(range.subType))) &&
      // #2994 from tapir: when the media type doesn't define a charset, it shouldn't be taken into account in the matching logic
      (range.charset == Wildcard || charset.forall(_.equalsIgnoreCase(range.charset))) &&
      // #309: when the main or sub types are wildcard, not taking into account the parameters
      // #3253 from tapir: checking the parameters only if they are present in the range
      (range.mainType == Wildcard || range.subType == Wildcard || {
        // the q value needs to be ignored - it has a different purpose
        val rangeParametersWithoutQ = range.otherParameters.filterNot { case (p, _) => p.equalsIgnoreCase("q") }
        // `otherParameters` needs to be fully equal to `range.otherParameters` (ignoring case)
        rangeParametersWithoutQ.isEmpty || caseFold(rangeParametersWithoutQ) == otherParametersLowerCased
      })

  def isApplication: Boolean = mainType.equalsIgnoreCase("application")

  def isAudio: Boolean = mainType.equalsIgnoreCase("audio")

  def isImage: Boolean = mainType.equalsIgnoreCase("image")

  def isMessage: Boolean = mainType.equalsIgnoreCase("message")

  def isMultipart: Boolean = mainType.equalsIgnoreCase("multipart")

  def isText: Boolean = mainType.equalsIgnoreCase("text")

  def isVideo: Boolean = mainType.equalsIgnoreCase("video")

  def isFont: Boolean = mainType.equalsIgnoreCase("font")

  def isExample: Boolean = mainType.equalsIgnoreCase("example")

  def isModel: Boolean = mainType.equalsIgnoreCase("model")

  // Cache 'toString' given that it's called in the hot path
  // of request processing to generate headers.
  private lazy val toStringCache: String = {
    val sb = new java.lang.StringBuilder(32) // "application/json; charset=utf-8".length == 31 ;)
    sb.append(mainType).append('/').append(subType)
    charset match {
      case x: Some[String] => Rfc9110.appendParameterValue(sb.append("; charset="), x.value)
      case _               => ()
    }
    otherParameters.foreach { case (p, v) =>
      if (p != "charset") Rfc9110.appendParameterValue(sb.append("; ").append(p).append('='), v)
      else ()
    }
    sb.toString
  }

  override def toString() = toStringCache
  override lazy val hashCode: Int = CaseConversion.caseFold(toString).hashCode

  override def equals(that: Any): Boolean =
    that match {
      case t: AnyRef if this.eq(t) => true
      case t: MediaType            => toString.equalsIgnoreCase(t.toString)
      case _                       => false
    }

  def equalsIgnoreParameters(that: MediaType): Boolean =
    mainType.equalsIgnoreCase(that.mainType) && subType.equalsIgnoreCase(that.subType)

  private def caseFold(parameters: Map[String, String]): Map[String, String] =
    parameters.map(x => (CaseConversion.caseFold(x._1), CaseConversion.caseFold(x._2)))

  private val otherParametersLowerCased: Map[String, String] = caseFold(otherParameters)
}

/** For a description of the behavior of `apply`, `parse`, `safeApply` and `unsafeApply` methods, see [[sttp.model]]. */
object MediaType extends MediaTypes {

  private def validateParameterValue(name: String, v: String): Option[String] =
    if (v.forall(Rfc9110.isQuotedStringCharacter)) None
    else Some(s"Value of parameter $name can not contain control characters other than tab, or characters above 0xFF")

  // toString writes the charset separately, and a receiver might use any of several same-named parameters
  private def validateParameterNames(parameters: Map[String, String]): Option[String] =
    parameters.keys
      .find(_.equalsIgnoreCase("charset"))
      .map(p => s"The charset must be set using the charset argument, not as a parameter: $p")
      .orElse(
        parameters.keys.toList
          .groupBy(CaseConversion.toLowerCaseAscii)
          .collectFirst {
            case (_, ps) if ps.size > 1 =>
              s"Multiple parameters with the same name, ignoring case: ${ps.mkString(", ")}"
          }
      )

  /** @throws IllegalArgumentException
    *   If the main type, sub type, charset or parameters contain illegal characters, or if parameter names repeat
    *   (ignoring case) or include `charset`.
    */
  def unsafeApply(
      mainType: String,
      subType: String,
      charset: Option[String] = None,
      parameters: Map[String, String] = Map.empty
  ): MediaType =
    safeApply(mainType, subType, charset, parameters).getOrThrow

  def safeApply(
      mainType: String,
      subType: String,
      charset: Option[String] = None,
      parameters: Map[String, String] = Map.empty
  ): Either[String, MediaType] =
    Rfc9110
      .validateToken("Main type", mainType)
      .orElse(Rfc9110.validateToken("Sub type", subType))
      .orElse(charset.flatMap(Rfc9110.validateToken("Charset", _)))
      .orElse(
        parameters.iterator
          .map { case (p, v) => Rfc9110.validateToken("Parameter name", p).orElse(validateParameterValue(p, v)) }
          .collectFirst { case Some(e) => e }
      )
      .orElse(validateParameterNames(parameters)) match {
      case None        => Right(apply(mainType, subType, charset, parameters))
      case Some(error) => Left(error)
    }

  // based on https://github.com/square/okhttp/blob/20cd3a0/okhttp/src/main/java/okhttp3/MediaType.kt#L94
  def parse(t: String): Either[String, MediaType] = {
    val typeSubtype = Patterns.TypeSubtype.matcher(t)
    if (typeSubtype.lookingAt()) {
      val (mainType, subType) = (typeSubtype.group(1), typeSubtype.group(2), typeSubtype.group(3)) match {
        // if there are nulls indicating no main and subtype then we expect a single * (group 3)
        // it's invalid according to rfc but is used by `HttpUrlConnection` https://bugs.openjdk.java.net/browse/JDK-8163921
        case (null, null, Wildcard) => (Wildcard, Wildcard)
        case (mainType, subType, _) =>
          (CaseConversion.toLowerCaseAscii(mainType), CaseConversion.toLowerCaseAscii(subType))
      }
      Patterns
        .parseMediaTypeParameters(t, offset = typeSubtype.end())
        .flatMap { params =>
          val charsetName = params.keys.find(_.equalsIgnoreCase("charset"))
          safeApply(mainType, subType, charsetName.map(params), charsetName.fold(params)(params - _)).left
            .map(e => s"""$e for: "$t"""")
        }
    } else Left(s"""No subtype found for: "$t"""")
  }

  def unsafeParse(s: String): MediaType = parse(s).getOrThrow

  /** @param mediaTypes
    *   Candidate media types
    * @param ranges
    *   Content type ranges, sorted in order of preference.
    */
  def bestMatch(mediaTypes: Seq[MediaType], ranges: Seq[ContentTypeRange]): Option[MediaType] = {
    var minMt: MediaType = null
    var minIndex = Int.MaxValue
    mediaTypes.foreach { mt =>
      val index = ranges.indexWhere(mt.matches)
      if (index >= 0 && minIndex > index) {
        minIndex = index
        minMt = mt
      }
    }
    Option(minMt)
  }

  // New MediaType must be added here to keep binary compatibility.
  // MiMa will fail with ReversedMissingMethodProblem otherwise.

  val ApplicationProblemJson: MediaType = MediaType("application", "problem+json")
  val ApplicationProblemXml: MediaType = MediaType("application", "problem+xml")
  val ApplicationYaml: MediaType = MediaType("application", "yaml")
}

// https://www.iana.org/assignments/media-types/media-types.xhtml
trait MediaTypes {
  val ApplicationGzip: MediaType = MediaType("application", "gzip")
  val ApplicationZip: MediaType = MediaType("application", "zip")
  val ApplicationJson: MediaType = MediaType("application", "json")
  val ApplicationOctetStream: MediaType = MediaType("application", "octet-stream")
  val ApplicationPdf: MediaType = MediaType("application", "pdf")
  val ApplicationRtf: MediaType = MediaType("application", "rtf")
  val ApplicationXhtml: MediaType = MediaType("application", "xhtml+xml")
  val ApplicationXml: MediaType = MediaType("application", "xml")
  val ApplicationXWwwFormUrlencoded: MediaType = MediaType("application", "x-www-form-urlencoded")

  val ImageGif: MediaType = MediaType("image", "gif")
  val ImageJpeg: MediaType = MediaType("image", "jpeg")
  val ImagePng: MediaType = MediaType("image", "png")
  val ImageTiff: MediaType = MediaType("image", "tiff")

  val MultipartFormData: MediaType = MediaType("multipart", "form-data")
  val MultipartMixed: MediaType = MediaType("multipart", "mixed")
  val MultipartAlternative: MediaType = MediaType("multipart", "alternative")

  val TextCacheManifest: MediaType = MediaType("text", "cache-manifest")
  val TextCalendar: MediaType = MediaType("text", "calendar")
  val TextCss: MediaType = MediaType("text", "css")
  val TextCsv: MediaType = MediaType("text", "csv")
  val TextEventStream: MediaType = MediaType("text", "event-stream")
  val TextJavascript: MediaType = MediaType("text", "javascript")
  val TextHtml: MediaType = MediaType("text", "html")
  val TextPlain: MediaType = MediaType("text", "plain")

  val TextPlainUtf8: MediaType = MediaType("text", "plain", Some("utf-8"))
}
