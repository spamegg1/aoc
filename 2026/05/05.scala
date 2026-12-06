package aoc2026.day05

object DataDefs:
  def checkSize(in: String, newIn: String) = if newIn.size > 4 then in else newIn

  enum Button:
    case Val(v: Int)
    case Mul(v: Int)
    case Div(v: Int)
    case Oct
    case Bksp
    case Repl(src: Int, tg: Int)

    def press(in: String): String = this match
      case Val(v) => checkSize(in, if in == "0" then v.toString else in ++ v.toString)
      case Mul(v) => checkSize(in, (in.toInt * v).toString)
      case Div(v) => (in.toInt / v).toString
      case Oct    => checkSize(in, in.toInt.toOctalString)
      case Bksp   => if in.length == 1 then "0" else in.init
      case Repl(src, tg) => in.replace(src.toString, tg.toString)

object Parsing:
  import DataDefs.*, Button.*

  def parseLine(line: String): Button = line match
    case s"[$i]" if i.toIntOption.isDefined => Val(i.toInt)
    case s"[*$i]"                           => Mul(i.toInt)
    case s"[/$i]"                           => Div(i.toInt)
    case "[oct]"                            => Oct
    case "[bksp]"                           => Bksp
    case s"[$i->$j]"                        => Repl(i.toInt, j.toInt)

  def parse(line: String) = line
    .split(" ")
    .toSeq
    .map(parseLine)

object Solving:
  import DataDefs.*

  def reachable(init: String, buttons: Seq[Button])(maxPress: Option[Int]): Int =
    var pressCt = 0
    var done    = false
    var vals    = Seq(init)

    while !done && (maxPress.isEmpty || pressCt < maxPress.get) do
      pressCt += 1
      val newVals = vals
        .flatMap: displayValue =>
          buttons.map: button =>
            button.press(displayValue)
        .distinct
        .diff(vals)
      if newVals.isEmpty then done = true
      else vals = vals ++ newVals

    vals.map(_.toInt).sum
  end reachable

  def solve(maxPr: Option[Int])(line: String) =
    reachable("0", Parsing.parse(line))(maxPr)
  val solve1 = solve(Some(3))
  val solve2 = solve(None)

object Test:
  val file = os.pwd / "2026" / "05" / "05.test.input.txt"
  val line = os.read.lines(file).head
  val res1 = Solving.solve1(line)
  val res2 = Solving.solve2(line)

object Main:
  val file = os.pwd / "2026" / "05" / "05.input.txt"
  val line = os.read.lines(file).head
  val res1 = Solving.solve1(line)
  val res2 = Solving.solve2(line)

@main
def run: Unit =
  println(Test.res1) // part 1: 4268
  println(Test.res2) // part 2: 35332647
  println(Main.res1) // part 1: 24395
  println(Main.res2) // part 2: 41656435
