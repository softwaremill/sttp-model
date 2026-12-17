package sttp.model.internal

import java.util.regex.Pattern

private[model] object Patterns {

  // only finds where a part ends; whether it's a valid token is checked using Rfc9110
  private val Part = """([^\s;=",/]+)"""
  val Type: Pattern = Pattern.compile(Part)
  val TypeSubtype: Pattern = Pattern.compile(s"$Part/$Part|([*])")
  private val OpeningQuote = "\""
  // when group 2 (an unquoted value) is null, the value is a quoted-string, read by `readQuotedString`
  val Parameter: Pattern = Pattern.compile(s";\\s*(?:$Part=(?:$Part|$OpeningQuote))?")
  val QValue: Pattern = Pattern.compile("(0\\.?\\d{0,3}?|\\.\\d{1,3}?|1\\.0{1,3}?)")

  def parseMediaTypeParameters(t: String, offset: Int): Either[String, Map[String, String]] = {
    var parameters: Map[String, String] = Map.empty
    // parameter names are case-insensitive: lower-cased name -> value
    var parametersLowerCased: Map[String, String] = Map.empty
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
        if (!Rfc9110.isToken(name))
          return Left(s"""Parameter is not formatted correctly: "${t.substring(s)}" for: "$t"""")
        val unquotedValue = parameter.group(2)
        val (value, end) = unquotedValue match {
          case null =>
            readQuotedString(t, parameter.end()) match {
              case Some(valueAndEnd) => valueAndEnd
              case None => return Left(s"""Parameter is not formatted correctly: "${t.substring(s)}" for: "$t"""")
            }
          case _ =>
            // If the token is 'single-quoted' it's invalid! But we're lenient and strip the quotes.
            val unquoted =
              if (unquotedValue.startsWith("'") && unquotedValue.endsWith("'") && unquotedValue.length > 2)
                unquotedValue.substring(1, unquotedValue.length - 1)
              else unquotedValue
            if (!Rfc9110.isToken(unquoted))
              return Left(s"""Parameter is not formatted correctly: "${t.substring(s)}" for: "$t"""")
            (unquoted, parameter.end())
        }

        val nameLowerCased = toLowerCaseAscii(name)
        parametersLowerCased.get(nameLowerCased) match {
          case Some(duplicate) =>
            return Left(s"""Multiple "$name" defined: "$duplicate" and: "$value" for: "$t"""")
          case _ => ()
        }

        parameters += name -> value
        parametersLowerCased += nameLowerCased -> value
        s = end
      }
    }
    Right(parameters)
  }

  /** Lower-cases ASCII letters only, independently of the default locale (e.g. `I` stays `i` in a Turkish locale). */
  def toLowerCaseAscii(s: String): String = {
    val cs = s.toCharArray
    var i = 0
    while (i < cs.length) {
      val c = cs(i)
      if (c >= 'A' && c <= 'Z') cs(i) = (c + ('a' - 'A')).toChar
      i += 1
    }
    new String(cs)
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
