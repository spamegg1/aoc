package aoc2026.day02

object DataDefs:
  val WaypointOrder  = "oygbvr"
  val Size           = WaypointOrder.size
  val LetterToOffset = WaypointOrder.toList.zip(LazyList.from(1)).toMap

object Parsing:
  def parseLine(line: String)   = line.toInt
  def parse(lines: Seq[String]) = lines map parseLine

object Solving:
  import DataDefs.*

  def solve1(line: String) =
    val indices  = line.map(LetterToOffset)
    val startPos = 0
    indices.foldLeft(startPos): (curPos, nextColour) =>
      val increment = Math.floorMod(nextColour - curPos - 1, Size) + 1
      curPos + increment

  def solve2(line: String) =
    val indices     = line.map(LetterToOffset)
    val finalColour = indices.minOption.getOrElse(Size)
    val wrapArounds = indices.length - 1
    (wrapArounds * Size) + finalColour

object Test:
  val file  = os.pwd / "2026" / "02" / "02.test.input.txt"
  val lines = os.read.lines(file)
  val res1  = lines map Solving.solve1
  val res2  = lines map Solving.solve2

object Main:
  val file  = os.pwd / "2026" / "02" / "02.input.txt"
  val lines = os.read.lines(file).head
  val res1  = Solving.solve1(lines)
  val res2  = Solving.solve2(lines)

@main
def run: Unit =
  println(Test.res1) // part 1: 16, 11, 30, 35, 16, 21, 37, 23
  println(Test.res2) // part 2: 25, 31, 31, 35, 32, 33, 55, 103
  println(Main.res1) // part 1: 3714
  println(Main.res2) // part 2: 6097
