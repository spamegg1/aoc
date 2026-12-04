package aoc2026.day01

object Parsing:
  def parseLine(line: String)   = line.toInt
  def parse(lines: Seq[String]) = lines map parseLine

object Solving:
  extension (nums: Seq[Int])
    def freqs = nums.groupMapReduce(identity)(_ => 1)(_ + _).toSeq

  def solve1(lines: Seq[String]) = Parsing
    .parse(lines)
    .freqs
    .sortBy(_._2)
    .reverse
    .take(3)
    .map(_._1)
    .product

  def solve2(lines: Seq[String]) = Parsing
    .parse(lines)
    .freqs
    .sortBy(_._2)
    .take(3)
    .map(_._1)
    .product

object Test:
  val file  = os.pwd / "2026" / "01" / "01.test.input.txt"
  val lines = os.read.lines(file)
  val res1  = Solving.solve1(lines)
  val res2  = Solving.solve2(lines)

object Main:
  val file  = os.pwd / "2026" / "01" / "01.input.txt"
  val lines = os.read.lines(file)
  val res1  = Solving.solve1(lines)
  val res2  = Solving.solve2(lines)

@main
def run: Unit =
  // println(Test.res1) // part 1: 186276
  println(Test.res2) // part 2: 193050
  // println(Main.res1) // part 1: 147517440
  println(Main.res2) // part 2: 333520242
