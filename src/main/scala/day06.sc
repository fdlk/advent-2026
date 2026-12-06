import common.loadPackets

import scala.annotation.tailrec
val input = loadPackets(List("day06.txt")).map {
  case s"${from}-${tos}" => (from.toInt -> tos.split(",").map(_.toInt).toList)
}

val edges = input.flatMap {
  case from -> tos => tos.map(Set(from, _))
}.toSet

val nodes = edges.flatten

val neighbors = nodes.map(node => node -> (edges.filter(_.contains(node)).flatten - node)).toMap

@tailrec
def maxDistanceToEdge(open: Set[Int], closed: Set[Int] = Set(), iterations: Int = 0): Int =
  if open.isEmpty then iterations
  else {
    val nextClosed = open ++ closed
    val nextOpen = open.flatMap(neighbors) -- nextClosed
    maxDistanceToEdge(nextOpen, nextClosed, iterations + 1)
  }

val part1 = nodes.minBy(node => maxDistanceToEdge(Set(node)))