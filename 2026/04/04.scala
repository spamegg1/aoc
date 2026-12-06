package aoc2026.day04

object Parsing:
  def validPair(x: Char, y: Char) = (x, y) match
    case (x, '?')         => Some(x)
    case ('?', y)         => Some(y)
    case (x, y) if x == y => Some(x)
    case _                => None

object Solving:
  import Parsing.validPair

  @annotation.tailrec
  def validInstr(instr: String, barcode: String): Boolean =
    val (cur, rem) = barcode.splitAt(instr.length)
    val applied    = instr.zip(cur).map(validPair)

    if applied.contains(None) then false
    else if rem == "" then true
    else validInstr(applied.flatten.mkString, rem)

  def shortest(barcode: String) =
    (for
      n <- (1 to barcode.length).toStream
      instr = barcode.take(n)
      if validInstr(instr, barcode)
    yield n).head

  def solve1(lines: Seq[String]) = lines.map(shortest).sum
  def solve2(lines: Seq[String]) = shortest(lines.mkString)

object Test:
  val file  = os.pwd / "2026" / "04" / "04.test.input.txt"
  val lines = os.read.lines(file)
  val res1  = Solving.solve1(lines)
  val res2  = Solving.solve2(lines)

object Main:
  val file  = os.pwd / "2026" / "04" / "04.input.txt"
  val lines = os.read.lines(file)
  val res1  = Solving.solve1(lines)
  val res2  = Solving.solve2(lines)

@main
def run: Unit =
  println(Test.res1) // part 1: 16
  println(Test.res2) // part 2: 29
  println(Main.res1) // part 1: 7843
  println(Main.res2) // part 2: 1581
