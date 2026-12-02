import common.loadPackets

import scala.annotation.tailrec

val program = loadPackets(List("day02.txt")).head.toList

val waypoints = LazyList.continually("roygbv".toList).flatten.tail

@tailrec
def distance(p: List[Char], w: LazyList[Char], soFar: Int = 0): Int = {
  if p == Nil then soFar
  else if p.head == w.head then distance (p.tail, w.tail, soFar + 1)
  else distance (p, w.tail, soFar + 1)
}

val part1 = distance(program, waypoints)