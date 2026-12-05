import common.loadPackets

import scala.annotation.tailrec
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

def pressAll(sequence: Seq[Button]): Int = sequence.foldLeft(0)(press)

def options(maxPresses: Int): Set[List[Button]] =
  if maxPresses == 0 then Set(Nil)
  else {
    val shorterSequences = options(maxPresses - 1)
    shorterSequences ++ buttons.flatMap(button => shorterSequences.map(button :: _))
  }

val part1 = options(3).map(pressAll).sum

def pressMaxFour(state: Int, button: Button): Option[Int] = press(state, button) match {
  case newState if newState > 9999 => None
  case newState => Some(newState)
}

@tailrec
def allReachable(soFar: Set[Int]): Set[Int] = {
  val next = soFar ++ buttons.flatMap(button => soFar.flatMap(pressMaxFour(_, button)))
  if (next == soFar) soFar else allReachable(next)
}

val part2 = allReachable(Set(0)).sum