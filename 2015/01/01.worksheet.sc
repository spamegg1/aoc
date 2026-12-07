object Solving:
  import util.boundary, boundary.break

  def solve1(line: String) = line.foldLeft(0): (acc, c) =>
    acc + (if c == '(' then 1 else -1)

  def solve2(line: String) =
    var index = 0
    var acc   = 0
    boundary:
      while 0 <= acc do
        val char = line(index)
        acc += (if char == '(' then 1 else -1)
        if acc < 0 then break()
        else index += 1
    index + 1

object Test:
  val file  = os.pwd / "2015" / "01" / "test"
  val lines = os.read.lines(file)
  val res1  = lines map Solving.solve1
// Test.res1 // part 1: 0,0,3,3,3,-1,-1,-3,-3

object Main:
  val file = os.pwd / "2015" / "01" / "input"
  val line = os.read(file)
  val res1 = Solving.solve1(line)
  val res2 = Solving.solve2(line)
// Main.res1 // part 1: 74
// Main.res2 // part 2: 1795
