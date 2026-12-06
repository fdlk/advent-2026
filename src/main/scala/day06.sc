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

val corners = neighbors.filter(_._2.size == 2).keys.toSet
val border = neighbors.filter(_._2.size == 3).keys.toSet

@tailrec
def puzzleBorder(soFar: List[Int]): List[Int] = {
  if corners.contains(soFar.head)
  then soFar
  else puzzleBorder(neighbors(soFar.head)
    .filter(corners ++ border)
    .filterNot(soFar.contains).head :: soFar)
}

val corner = corners.head
val puzzledBorder = puzzleBorder(List(neighbors(corner).head, corner))

@tailrec
def puzzle(soFar: List[List[Int]]): List[List[Int]] = {
  val closed = soFar.flatten.toSet
  if closed == nodes
  then soFar
  else puzzle(soFar.head.map(node => neighbors(node).filterNot(closed).head) :: soFar)
}

val lights = puzzle(List(puzzledBorder))

val coordinates = (for {
  x <- lights.indices
  y <- lights.head.indices
} yield lights(x)(y) -> (x, y)).toMap

val p1 = coordinates(1)
val p2 = coordinates(2)
val p3 = coordinates(3)
val p2026 = coordinates(2026)

// De gevraagde x en y zijn allebei lineaire functies van deze x en y en er zijn 3 voorbeelden waarmee hij af te leiden is
// https://www.wolframalpha.com/input?i=47+%3D+36+a+%2B+13+b+%2B+c%2C+29+%3D+7+a+%2B+31+b+%2B+c%2C+56+%3D+31+a+%2B+4b+%2B+c%2C+x+%3D+10+a+%2B+14+b+%2B+c
// https://www.wolframalpha.com/input?i=30+%3D+36+a+%2B+13+b+%2B+c%2C+59+%3D+7+a+%2B+31+b+%2B+c%2C+35+%3D+31+a+%2B+4b+%2B+c%2C+y%3D+10+a+%2B+14+b+%2B+c