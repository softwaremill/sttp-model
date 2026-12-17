package sttp.model.internal

/** Case conversions which don't depend on the default locale. `String.toLowerCase` and `toUpperCase` do: in Turkish and
  * Azeri locales, `"I".toLowerCase` is `"ı"` (and Lithuanian has its own rules), so e.g. `"AUTHORIZATION"` wouldn't
  * match `"authorization"`.
  */
private[model] object CaseConversion {

  /** Converts ASCII letters only. Use when parsing, before validating tokens: a full conversion could turn invalid
    * input into a valid token (e.g. `"\u212A"`, the Kelvin sign, lower-cases to `"k"`). Valid tokens are ASCII-only, so
    * nothing is lost.
    */
  def toLowerCaseAscii(s: String): String = mapChars(s)(c => if (c >= 'A' && c <= 'Z') (c + ('a' - 'A')).toChar else c)

  /** Converts ASCII letters only, see [[toLowerCaseAscii]]. */
  def toUpperCaseAscii(s: String): String = mapChars(s)(c => if (c >= 'a' && c <= 'z') (c - ('a' - 'A')).toChar else c)

  /** Strings which are equal using `equalsIgnoreCase` have equal case-folded forms. Use e.g. in `hashCode`, to agree
    * with an `equals` which uses `equalsIgnoreCase`.
    *
    * Lower-casing alone isn't enough: `equalsIgnoreCase` also compares the upper-case forms, so e.g. `"ſ"` (long s)
    * equals `"s"`, while `"ſ".toLowerCase` is `"ſ"`. This only differs for a few characters (e.g. `ſ`, `µ`, `ς`, the
    * Kelvin and Ohm signs), not for ordinary letters.
    */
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
