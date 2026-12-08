import scala.collection.mutable

class JsonParser(input: String):
  private var pos = 0
  private val s = input

  def parse(): Json =
    skipWs()
    val v = parseValue()
    skipWs()
    if pos < s.length then throw new RuntimeException(s"Лишние символы в JSON, позиция $pos")
    v

  private def skipWs(): Unit =
    while pos < s.length && s.charAt(pos).isWhitespace do pos += 1

  private def parseValue(): Json =
    if pos >= s.length then throw new RuntimeException("Неожиданный конец JSON")
    s.charAt(pos) match
      case '{' => parseObject()
      case '[' => parseArray()
      case '"' => JStr(parseString())
      case 't' =>
        if s.startsWith("true", pos) then { pos += 4; JBool(true) }
        else throw new RuntimeException(s"Ожидалось true в позиции $pos")
      case 'f' =>
        if s.startsWith("false", pos) then { pos += 5; JBool(false) }
        else throw new RuntimeException(s"Ожидалось false в позиции $pos")
      case 'n' =>
        if s.startsWith("null", pos) then { pos += 4; JNull }
        else throw new RuntimeException(s"Ожидалось null в позиции $pos")
      case _ => parseNumber()

  private def parseObject(): Json =
    expect('{')
    skipWs()
    val fields = mutable.LinkedHashMap[String, Json]()
    if pos < s.length && s.charAt(pos) == '}' then
      pos += 1
      JObj(fields.toMap)
    else
      var continue = true
      while continue do
        skipWs()
        val key = parseString()
        skipWs()
        expect(':')
        skipWs()
        val value = parseValue()
        fields(key) = value
        skipWs()
        if pos < s.length && s.charAt(pos) == ',' then pos += 1
        else continue = false
      skipWs()
      expect('}')
      JObj(fields.toMap)

  private def parseArray(): Json =
    expect('[')
    skipWs()
    val items = mutable.ArrayBuffer[Json]()
    if pos < s.length && s.charAt(pos) == ']' then
      pos += 1
      JArr(items.toList)
    else
      var continue = true
      while continue do
        skipWs()
        items += parseValue()
        skipWs()
        if pos < s.length && s.charAt(pos) == ',' then pos += 1
        else continue = false
      skipWs()
      expect(']')
      JArr(items.toList)

  private def parseString(): String =
    expect('"')
    val sb = new StringBuilder
    var done = false
    while !done do
      if pos >= s.length then throw new RuntimeException("Незакрытая строка в JSON")
      val c = s.charAt(pos)
      pos += 1
      c match
        case '"' => done = true
        case '\\' =>
          if pos >= s.length then throw new RuntimeException("Незавершённый escape в JSON")
          val e = s.charAt(pos); pos += 1
          e match
            case '"' => sb.append('"')
            case '\\' => sb.append('\\')
            case '/' => sb.append('/')
            case 'n' => sb.append('\n')
            case 'r' => sb.append('\r')
            case 't' => sb.append('\t')
            case 'b' => sb.append('\b')
            case 'f' => sb.append('\f')
            case 'u' =>
              if pos + 4 > s.length then throw new RuntimeException("Некорректный \\u escape")
              val hex = s.substring(pos, pos + 4)
              pos += 4
              sb.append(Integer.parseInt(hex, 16).toChar)
            case _ => throw new RuntimeException(s"Неизвестный escape $e")
        case c => sb.append(c)
    sb.toString

  private def parseNumber(): Json =
    val start = pos
    if pos < s.length && (s.charAt(pos) == '-' || s.charAt(pos) == '+') then pos += 1
    while pos < s.length && (s.charAt(pos).isDigit || s.charAt(pos) == '.' ||
      s.charAt(pos) == 'e' || s.charAt(pos) == 'E' || s.charAt(pos) == '+' ||
      s.charAt(pos) == '-') do pos += 1
    val token = s.substring(start, pos)
    if token.isEmpty then throw new RuntimeException(s"Ожидалось число в позиции $start")
    JNum(token.toDouble)

  private def expect(c: Char): Unit =
    skipWs()
    if pos >= s.length || s.charAt(pos) != c then
      throw new RuntimeException(s"Ожидался символ '$c' в позиции $pos")
    pos += 1
