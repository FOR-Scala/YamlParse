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

  /** The numeric forms of a plain scalar (§10.3), classified in one pass. */
  enum CoreNumber:
    case Decimal, Octal, Hex, Float, Infinity, NaN, Not

  /** Classifies the Core `!!int`/`!!float` forms. */
  def coreNumber(s: String): CoreNumber =
    var i = 0
    if i < s.length && (s(i) == '-' || s(i) == '+') then i += 1
    if i >= s.length then return CoreNumber.Not
    if s(i) == '.' then
      val rest = s.length - i
      if rest == 4 && (s.startsWith(".inf", i) || s.startsWith(".Inf", i) || s.startsWith(".INF", i)) then
        CoreNumber.Infinity
      else if i == 0 && rest == 4 && (s == ".nan" || s == ".NaN" || s == ".NAN") then CoreNumber.NaN
      else
        val j = digits(s, i + 1)
        if j > i + 1 && exponent(s, j) == s.length then CoreNumber.Float else CoreNumber.Not
    else if i == 0 && s.length > 2 && s(0) == '0' && s(1) == 'o' then
      if allFrom(s, 2, isOctDigit) then CoreNumber.Octal else CoreNumber.Not
    else if i == 0 && s.length > 2 && s(0) == '0' && s(1) == 'x' then
      if allFrom(s, 2, isHexDigit) then CoreNumber.Hex else CoreNumber.Not
    else if isDigit(s(i)) then
      var j = digits(s, i)
      var fraction = false
      if j < s.length && s(j) == '.' then
        fraction = true
        j = digits(s, j + 1)
      val end = exponent(s, j)
      if end != s.length then CoreNumber.Not
      else if fraction || end != j then CoreNumber.Float
      else CoreNumber.Decimal
    else CoreNumber.Not

  /** §10.3 Core `!!int`: `[-+]?[0-9]+|0o[0-7]+|0x[0-9a-fA-F]+`. */
  def coreInt(s: String): Boolean = coreNumber(s) match
    case CoreNumber.Decimal | CoreNumber.Octal | CoreNumber.Hex => true
    case _                                                      => false

  /** §10.3 Core `!!float`: `[-+]?(?:\.[0-9]+|[0-9]+(?:\.[0-9]*)?)(?:[eE][-+]?[0-9]+)?` plus the signed `.inf` forms and
    * the unsigned `.nan` forms (it also matches the decimal int form, as the regex does).
    */
  def coreFloat(s: String): Boolean = coreNumber(s) match
    case CoreNumber.Decimal | CoreNumber.Float | CoreNumber.Infinity | CoreNumber.NaN => true
    case _                                                                            => false

  /** The JSON number forms of a plain scalar (§10.2), classified in one pass. */
  enum JsonNumber:
    case Int, Float, Not

  /** Classifies the JSON number forms: `-?(?:0|[1-9][0-9]*)(?:\.[0-9]*)?(?:[eE][-+]?[0-9]+)?`. */
  def jsonNumber(s: String): JsonNumber =
    var i = 0
    if i < s.length && s(i) == '-' then i += 1
    if i >= s.length then return JsonNumber.Not
    if s(i) == '0' then i += 1
    else if s(i) >= '1' && s(i) <= '9' then i = digits(s, i)
    else return JsonNumber.Not
    var fraction = false
    if i < s.length && s(i) == '.' then
      fraction = true
      i = digits(s, i + 1)
    val end = exponent(s, i)
    if end != s.length then JsonNumber.Not
    else if fraction || end != i then JsonNumber.Float
    else JsonNumber.Int

  /** §10.2 JSON `!!int`: `-?(?:0|[1-9][0-9]*)`. */
  def jsonInt(s: String): Boolean = jsonNumber(s) == JsonNumber.Int

  /** §10.2 JSON `!!float`: `-?(?:0|[1-9][0-9]*)(?:\.[0-9]*)?(?:[eE][-+]?[0-9]+)?` (it also matches the int form). */
  def jsonFloat(s: String): Boolean = jsonNumber(s) != JsonNumber.Not
