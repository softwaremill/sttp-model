package sttp.model.internal

//https://www.rfc-editor.org/rfc/rfc9110.html#name-field-values
private[model] object Rfc9110 {
  private val availableWhitespaces = "\\x09\\x20"
  private val VCHAR = "\\x21-\\x7E"
  private val regex = s"^(?:^[$VCHAR]+([$availableWhitespaces]+[$VCHAR]+)*)?$$"

  def validateFieldValue(v: String): Option[String] = {
    if (v.matches(regex)) None
    else
      Some(
        """Invalid header value. The header value cannot have leading or trailing whitespace
          |and must consist of visible US-ASCII characters, including space and horizontal tab.""".stripMargin
          .replaceAll("\n", " ")
      )
  }

  // keep in sync with Patterns.Token
  private val TokenCharacters = FastCharSet(
    (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9')).toSet ++ "!#$%&'*+-.^_`|~".toSet
  )

  private def isToken(v: String): Boolean = v.nonEmpty && v.forall(TokenCharacters.contains)

  // https://www.rfc-editor.org/rfc/rfc9110#section-5.6.2
  // stricter than Rfc2616.validateToken: also rejects empty and non-ASCII values
  def validateToken(component: String, v: String): Option[String] =
    if (isToken(v)) None
    else Some(s"$component must be non-empty and contain only ASCII letters, digits or any of: !#$$%&'*+-.^_`|~")

  /** Characters allowed in a quoted-string, either directly or escaped (see
    * https://www.rfc-editor.org/rfc/rfc9110#section-5.6.4). `"` and `\` must be escaped.
    */
  def isQuotedStringCharacter(c: Char): Boolean =
    c == '\t' || (c >= ' ' && c <= '~') || (c >= '\u0080' && c <= '\u00ff')

  /** Appends a parameter value as a token, or as a quoted-string if it's not a valid token. Characters for which
    * `isQuotedStringCharacter` is false are appended as-is, so the result is a valid quoted-string only for validated
    * values.
    */
  def appendParameterValue(sb: java.lang.StringBuilder, v: String): java.lang.StringBuilder =
    if (isToken(v)) sb.append(v)
    else {
      sb.append('"')
      v.foreach { c =>
        if (c == '"' || c == '\\') sb.append('\\') else ()
        sb.append(c)
      }
      sb.append('"')
    }
}
