package sttp.model.internal

import java.util.regex.Pattern

private[model] object Patterns {

  /** token can consist any char except separators defined in rfc https://tools.ietf.org/html/rfc2616#section-2.2
    */
  private val Token = "([a-zA-Z0-9-!#$%&'*+.^_`{|}~]+)"
  val Type: Pattern = Pattern.compile(s"$Token")
  val TypeSubtype: Pattern = Pattern.compile(s"$Token/$Token|([*])")
  private val OpeningQuote = "(\")"
  // group 3 matches the opening quote of a quoted-string, which is then read by `readQuotedString`
  val Parameter: Pattern = Pattern.compile(s";\\s*(?:$Token=(?:$Token|$OpeningQuote))?")
  val QValue: Pattern = Pattern.compile("(0\\.?\\d{0,3}?|\\.\\d{1,3}?|1\\.0{1,3}?)")

  def parseMediaTypeParameters(t: String, offset: Int): Either[String, Map[String, String]] = {
    var parameters: Map[String, String] = Map.empty
    val parameter = Parameter.matcher(t)
    var s = offset
    val length = t.length

    while (s < length) {
      parameter.region(s, length)
      if (!parameter.lookingAt()) {
        return Left(s"""Parameter is not formatted correctly: "${t.substring(s)}" for: "$t"""")
      }

      val name = parameter.group(1)
      if (name == null) {
        s = parameter.end()
      } else {
        val token = parameter.group(2)
        var end = parameter.end()
        val strippedToken = token match {
          case null =>
            readQuotedString(t, end) match {
              case Some((value, valueEnd)) => end = valueEnd; value
              case None => return Left(s"""Parameter is not formatted correctly: "${t.substring(s)}" for: "$t"""")
            }
          case _ if token.startsWith("'") && token.endsWith("'") && token.length > 2 =>
            // If the token is 'single-quoted' it's invalid! But we're lenient and strip the quotes.
            token.substring(1, token.length - 1)
          case _ => token
        }

        parameters.get(`name`) match {
          case Some(duplicate) =>
            return Left(s"""Multiple "$name" defined: "$duplicate" and: "$strippedToken" for: "$t"""")
          case _ => ()
        }

        parameters += name -> strippedToken
        s = end
      }
    }
    Right(parameters)
  }

  /** Reads the rest of a quoted-string, starting just after the opening quote.
    *
    * @return
    *   The unescaped value and the index just after the closing quote, or `None` if the quoted-string is not valid.
    */
  // not a regex, as the JVM's regex engine needs stack space proportional to the length of such a value
  private def readQuotedString(t: String, start: Int): Option[(String, Int)] = {
    val sb = new java.lang.StringBuilder
    var i = start
    while (i < t.length) {
      val c = t.charAt(i)
      if (c == '"') return Some((sb.toString, i + 1))
      else if (c == '\\') {
        if (i + 1 < t.length && Rfc9110.isQuotedStringCharacter(t.charAt(i + 1))) {
          sb.append(t.charAt(i + 1))
          i += 2
        } else return None
      } else if (Rfc9110.isQuotedStringCharacter(c)) {
        sb.append(c)
        i += 1
      } else return None
    }
    None
  }
}
