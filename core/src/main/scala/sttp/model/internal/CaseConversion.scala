package sttp.model.internal

/** Case conversions which don't depend on the default locale (e.g. in a Turkish locale, `"I".toLowerCase` is `"ı"`). */
private[model] object CaseConversion {

  /** Converts ASCII letters only. Use when parsing, so that non-ASCII characters stay invalid. */
  def toLowerCaseAscii(s: String): String = mapChars(s)(c => if (c >= 'A' && c <= 'Z') (c + ('a' - 'A')).toChar else c)

  /** Converts ASCII letters only. Use when parsing, so that non-ASCII characters stay invalid. */
  def toUpperCaseAscii(s: String): String = mapChars(s)(c => if (c >= 'a' && c <= 'z') (c - ('a' - 'A')).toChar else c)

  /** Strings which are equal using `equalsIgnoreCase` have equal case-folded forms. Use e.g. in `hashCode`. */
  def caseFold(s: String): String = mapChars(s)(c => Character.toLowerCase(Character.toUpperCase(c)))

  private def mapChars(s: String)(f: Char => Char): String = {
    val cs = s.toCharArray
    var i = 0
    while (i < cs.length) {
      cs(i) = f(cs(i))
      i += 1
    }
    new String(cs)
  }
}
