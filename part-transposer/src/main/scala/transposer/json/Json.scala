package transposer.json

/** Tiny JSON AST + parser + serializer, enough for this service's API. */
enum Json:
  case Obj(fields: List[(String, Json)])
  case Arr(items: List[Json])
  case Str(value: String)
  case Num(value: Double)
  case Bool(value: Boolean)
  case Null

object Json:
  def obj(fields: (String, Json)*): Json.Obj = Json.Obj(fields.toList)
  def arr(items: Json*): Json.Arr = Json.Arr(items.toList)
  def str(s: String): Json.Str = Json.Str(s)
  def num(n: Double): Json.Num = Json.Num(n)
  def int(n: Int): Json.Num = Json.Num(n.toDouble)
  def bool(b: Boolean): Json.Bool = Json.Bool(b)

  extension (o: Json.Obj)
    def get(key: String): Option[Json] = o.fields.collectFirst { case (k, v) if k == key => v }
    def str(key: String): Option[String] = get(key).collect { case Json.Str(v) => v }
    def num(key: String): Option[Double] = get(key).collect { case Json.Num(v) => v }
    def obj(key: String): Option[Json.Obj] = get(key).collect { case v: Json.Obj => v }
    def arr(key: String): Option[List[Json]] = get(key).collect { case Json.Arr(v) => v }
    def bool(key: String): Option[Boolean] = get(key).collect { case Json.Bool(v) => v }

  // ---------- serializer ----------

  def write(j: Json): String =
    val sb = StringBuilder()
    def raw(s: String): Unit = sb.append(s)
    def string(s: String): Unit =
      raw("\"")
      s.foreach:
        case '"'  => raw("\\\"")
        case '\\' => raw("\\\\")
        case '\n' => raw("\\n")
        case '\r' => raw("\\r")
        case '\t' => raw("\\t")
        case c if c < 0x20 => raw(f"\\u${c.toInt}%04x")
        case c    => raw(c.toString)
      raw("\"")
    def number(n: Double): Unit =
      if n.isWhole && !n.isInfinite then raw(n.toLong.toString)
      else raw(n.toString)
    def go(v: Json): Unit = v match
      case Json.Null       => raw("null")
      case Json.Bool(b)    => raw(if b then "true" else "false")
      case Json.Num(n)     => number(n)
      case Json.Str(s)     => string(s)
      case Json.Arr(items) =>
        raw("[")
        items.zipWithIndex.foreach: (it, i) =>
          if i > 0 then raw(",")
          go(it)
        raw("]")
      case Json.Obj(fields) =>
        raw("{")
        fields.zipWithIndex.foreach:
          case ((k, vv), i) =>
            if i > 0 then raw(",")
            string(k); raw(":"); go(vv)
        raw("}")
    go(j)
    sb.toString

  // ---------- parser ----------

  final class ParseError(msg: String) extends RuntimeException(msg)

  def parse(input: String): Either[String, Json] =
    try Right(new Parser(input).parseValue())
    catch case e: ParseError => Left(e.getMessage)

  private final class Parser(s: String):
    private var i = 0

    def parseValue(): Json =
      skipWs()
      if i >= s.length then throw new ParseError("unexpected end of input")
      s(i) match
        case '{' => parseObject()
        case '[' => parseArray()
        case '"' => Json.Str(parseString())
        case 't' | 'f' => parseBool()
        case 'n' => parseNull()
        case c if c == '-' || c.isDigit => parseNumber()
        case c => throw new ParseError(s"unexpected character '$c' at $i")

    private def skipWs(): Unit =
      while i < s.length && s(i).isWhitespace do i += 1

    private def parseObject(): Json.Obj =
      i += 1 // {
      val fields = List.newBuilder[(String, Json)]
      skipWs()
      if s(i) == '}' then i += 1
      else
        var continue = true
        while continue do
          skipWs()
          val key = parseString()
          skipWs()
          if i >= s.length || s(i) != ':' then throw new ParseError(s"expected ':' at $i")
          i += 1
          fields += (key -> parseValue())
          skipWs()
          if i < s.length && s(i) == ',' then i += 1
          else
            if i >= s.length || s(i) != '}' then throw new ParseError(s"expected '}' at $i")
            i += 1
            continue = false
      Json.Obj(fields.result())

    private def parseArray(): Json.Arr =
      i += 1 // [
      val items = List.newBuilder[Json]
      skipWs()
      if s(i) == ']' then i += 1
      else
        var continue = true
        while continue do
          items += parseValue()
          skipWs()
          if i < s.length && s(i) == ',' then i += 1
          else
            if i >= s.length || s(i) != ']' then throw new ParseError(s"expected ']' at $i")
            i += 1
            continue = false
      Json.Arr(items.result())

    private def parseString(): String =
      if s(i) != '"' then throw new ParseError(s"expected string at $i")
      i += 1
      val sb = StringBuilder()
      while i < s.length && s(i) != '"' do
        val c = s(i)
        if c == '\\' then
          i += 1
          if i >= s.length then throw new ParseError("bad escape")
          s(i) match
            case '"'  => sb.append('"')
            case '\\' => sb.append('\\')
            case '/'  => sb.append('/')
            case 'n'  => sb.append('\n')
            case 't'  => sb.append('\t')
            case 'r'  => sb.append('\r')
            case 'b'  => sb.append('\b')
            case 'f'  => sb.append('\f')
            case 'u' =>
              val hex = s.substring(i + 1, i + 5)
              sb.append(Integer.parseInt(hex, 16).toChar)
              i += 4
            case other => throw new ParseError(s"bad escape \\$other")
          i += 1
        else
          sb.append(c); i += 1
      if i >= s.length then throw new ParseError("unterminated string")
      i += 1
      sb.toString

    private def parseBool(): Json.Bool =
      if s.startsWith("true", i) then
        i += 4
        Json.Bool(true)
      else if s.startsWith("false", i) then
        i += 5
        Json.Bool(false)
      else throw new ParseError(s"bad literal at $i")

    private def parseNull(): Json =
      if s.startsWith("null", i) then
        i += 4
        Json.Null
      else throw new ParseError(s"bad literal at $i")

    private def parseNumber(): Json.Num =
      val start = i
      if s(i) == '-' then i += 1
      while i < s.length && s(i).isDigit do i += 1
      if i < s.length && s(i) == '.' then
        i += 1
        while i < s.length && s(i).isDigit do i += 1
      if i < s.length && (s(i) == 'e' || s(i) == 'E') then
        i += 1
        if i < s.length && (s(i) == '+' || s(i) == '-') then i += 1
        while i < s.length && s(i).isDigit do i += 1
      Json.Num(s.substring(start, i).toDouble)
