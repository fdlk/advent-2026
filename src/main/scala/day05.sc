import common.loadPackets
val input = loadPackets(List("day05.txt"))
val buttons = input.head.split(" ")

type Button = String

def press(state: Int, button: Button): Int = button match {
  case s"[oct]" => state.toOctalString.toInt
  case s"[bksp]" => state / 10
  case s"[*$digit]" => state * digit.toInt
  case s"[/$digit]" => state / digit.toInt
  case s"[$from->$to]" => state.toString.replaceAll(from, to).toInt
  case s"[$digit]" => state * 10 + digit.toInt
}

def pressAll(buttons: Seq[Button]): Int = buttons.foldLeft(0)(press)

def options(maxPresses: Int): Set[List[Button]] =
  if maxPresses == 0 then Set(Nil)
  else {
    val foo = options(maxPresses - 1)
    foo ++ buttons.flatMap(button => foo.map(button :: _))
  }

val part1 = options(3).map(pressAll).sum

