import common.loadPackets

import scala.annotation.tailrec

val input = loadPackets(List("day11.txt"))

def check(guard: String): Long => Boolean = guard match {
  case s"acc > ${threshold}" =>
    val limit = threshold.toLong
    acc => acc > limit
  case s"acc < ${threshold}" =>
    val limit = threshold.toLong
    acc => acc < limit
}

@tailrec
def execute(acc: Long, line: String): Long = line match {
  case s"${instruction} if ${guard}" => if check(guard)(acc) then execute(acc, instruction) else acc
  case s"${instruction} if ${guard}" => if check(guard)(acc) then execute(acc, instruction) else acc
  case s"acc = acc + ${x}" => acc + x.toLong
  case s"acc = ${x} - acc" => x.toLong - acc
}

val part1 = input.foldLeft(2026L)(execute)

def invert(instruction: String): Long => Long = instruction match {
  case s"acc = acc + ${x}" =>
    val amount = x.toLong
    acc => acc - amount
  case s"acc = ${x} - acc" =>
    val constant = x.toLong
    acc => constant - acc
}

def comeFrom(accs: Set[Long], line: String): Set[Long] = line match {
  case s"${instruction} if ${guard}" =>
    val c = check(guard)
    val i = invert(instruction)
    accs.filterNot(c) ++ accs.map(i).filter(c)
  case _ => accs.map(invert(line))
}

val part2 = input.reverse.foldLeft(Set(2026L))(comeFrom).size