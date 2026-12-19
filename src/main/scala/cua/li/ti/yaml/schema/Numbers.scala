package cua.li.ti.yaml.schema

/** Numeric scalar classification for §10.2/§10.3, hand-written instead of regular expressions: each predicate accepts
  * exactly the language of the corresponding spec regex (kept as an oracle in SchemaDispatchSuite).
  */
private[schema] object Numbers:

  private def isDigit(c: Char): Boolean = c >= '0' && c <= '9'
  private def isOctDigit(c: Char): Boolean = c >= '0' && c <= '7'
  private def isHexDigit(c: Char): Boolean =
    isDigit(c) || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

  /** End index of the digit run starting at `i0`. */
  private def digits(s: String, i0: Int): Int =
    var i = i0
    while i < s.length && isDigit(s(i)) do i += 1
    i

  /** Whether `s` from `i` is a non-empty run of characters accepted by `ok`. */
  private def allFrom(s: String, i: Int, ok: Char => Boolean): Boolean =
    if i >= s.length then false
    else
      var j = i
      var good = true
      while good && j < s.length do
        if !ok(s(j)) then good = false
        j += 1
      good

  /** An optional exponent at `i`; the end index, or -1 when malformed. */
  private def exponent(s: String, i0: Int): Int =
    if i0 < s.length && (s(i0) == 'e' || s(i0) == 'E') then
      var i = i0 + 1
      if i < s.length && (s(i) == '-' || s(i) == '+') then i += 1
      val j = digits(s, i)
      if j == i then -1 else j
    else i0

  /** §10.3 `!!int` decimal form: `[-+]?[0-9]+`. */
  def decimalInt(s: String): Boolean =
    var i = 0
    if i < s.length && (s(i) == '-' || s(i) == '+') then i += 1
    i < s.length && digits(s, i) == s.length

  /** §10.3 `!!int` octal form: `0o[0-7]+`. */
  def octalInt(s: String): Boolean =
    s.length > 2 && s.startsWith("0o") && allFrom(s, 2, isOctDigit)

  /** §10.3 `!!int` hexadecimal form: `0x[0-9a-fA-F]+`. */
  def hexInt(s: String): Boolean =
    s.length > 2 && s.startsWith("0x") && allFrom(s, 2, isHexDigit)

  /** §10.3 Core `!!int`: `[-+]?[0-9]+|0o[0-7]+|0x[0-9a-fA-F]+`. */
  def coreInt(s: String): Boolean = decimalInt(s) || octalInt(s) || hexInt(s)

  /** §10.3 Core `!!float`: `[-+]?(?:\.[0-9]+|[0-9]+(?:\.[0-9]*)?)(?:[eE][-+]?[0-9]+)?` plus the signed `.inf` forms and
    * the unsigned `.nan` forms.
    */
  def coreFloat(s: String): Boolean =
    coreInfinity(s) || coreNaN(s) || finiteFloat(s)

  /** Signed `.inf`/`.Inf`/`.INF`. */
  private def coreInfinity(s: String): Boolean =
    val body = if s.startsWith("+") || s.startsWith("-") then s.drop(1) else s
    body == ".inf" || body == ".Inf" || body == ".INF"

  /** Unsigned `.nan`/`.NaN`/`.NAN`. */
  private def coreNaN(s: String): Boolean = s == ".nan" || s == ".NaN" || s == ".NAN"

  /** `[-+]?(?:\.[0-9]+|[0-9]+(?:\.[0-9]*)?)(?:[eE][-+]?[0-9]+)?` */
  private def finiteFloat(s: String): Boolean =
    var i = 0
    if i < s.length && (s(i) == '-' || s(i) == '+') then i += 1
    var mantissa = false
    if i < s.length && s(i) == '.' then
      val j = digits(s, i + 1)
      if j > i + 1 then
        i = j
        mantissa = true
    else
      val j = digits(s, i)
      if j > i then
        i = j
        if i < s.length && s(i) == '.' then i = digits(s, i + 1)
        mantissa = true
    if !mantissa then false
    else
      val end = exponent(s, i)
      end == s.length

  /** §10.2 JSON `!!int`: `-?(?:0|[1-9][0-9]*)`. */
  def jsonInt(s: String): Boolean =
    var i = 0
    if i < s.length && s(i) == '-' then i += 1
    if i >= s.length then false
    else if s(i) == '0' then i + 1 == s.length
    else if s(i) >= '1' && s(i) <= '9' then digits(s, i) == s.length
    else false

  /** §10.2 JSON `!!float`: `-?(?:0|[1-9][0-9]*)(?:\.[0-9]*)?(?:[eE][-+]?[0-9]+)?`. */
  def jsonFloat(s: String): Boolean =
    var i = 0
    if i < s.length && s(i) == '-' then i += 1
    if i >= s.length || (s(i) != '0' && !(s(i) >= '1' && s(i) <= '9')) then false
    else
      if s(i) == '0' then i += 1 else i = digits(s, i)
      if i < s.length && s(i) == '.' then i = digits(s, i + 1)
      val end = exponent(s, i)
      end == s.length
