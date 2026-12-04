package aoc2026.day03

object DataDefs:
  case class Forest(map: Vector[Vector[Boolean]]):
    def hasTree(x: Int, y: Int): Boolean =
      map.lift(y).flatMap(_.lift(x)).getOrElse(false)

    val trees: Seq[(x: Int, y: Int)] =
      for
        y <- map.indices
        x <- map(y).indices
        if map(y)(x)
      yield (x, y)

object Parsing:
  import DataDefs.Forest

  def parseLine(line: String) = line
    .map: char =>
      char match
        case '#' => true
        case '.' => false
    .toVector

  def parse(lines: Seq[String]) = Forest(lines.map(parseLine).toVector)

object Solving:
  def solve1(lines: Seq[String]) =
    val forest = Parsing.parse(lines)
    (for
      t1 <- forest.trees
      t2 <- forest.trees
      if t2.y == t1.y && t2.x > t1.x
      side = t2.x - t1.x
      if forest.hasTree(t1.x, t1.y + side) && forest.hasTree(t2.x, t2.y + side)
    yield 1).sum

  def solve2(lines: Seq[String]) =
    val forest = Parsing.parse(lines)
    (for
      t1 <- forest.trees
      t2 <- forest.trees
      if t2.y >= t1.y && t2.x > t1.x
      dx = t2.x - t1.x
      dy = t2.y - t1.y
      if forest.hasTree(t1.x - dy, t1.y + dx)
        && forest.hasTree(t2.x - dy, t2.y + dx)
    yield 1).sum

object Test:
  val file  = os.pwd / "2026" / "03" / "03.test.input.txt"
  val lines = os.read.lines(file)
  val res1  = Solving.solve1(lines)
  val res2  = Solving.solve2(lines)

object Main:
  val file  = os.pwd / "2026" / "03" / "03.input.txt"
  val lines = os.read.lines(file)
  val res1  = Solving.solve1(lines)
  val res2  = Solving.solve2(lines)

@main
def run: Unit =
  println(Test.res1) // 30
  println(Test.res2) // 50
  println(Main.res1) // 371
  println(Main.res2) // 1907
