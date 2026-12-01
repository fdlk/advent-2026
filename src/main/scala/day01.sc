import common.loadPackets

val input = loadPackets(List("day01.txt")).
  map(_.toLong)

val rankedIds = input.groupMapReduce(identity)(_ => 1)(_ + _).toList.sortBy(_._2).map(_._1)
val part1 = rankedIds.takeRight(3).product
val part2 = rankedIds.take(3).product