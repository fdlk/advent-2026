import common.loadPackets

val colors = "roygbv"
val waypoints = LazyList.continually(colors.toList).flatten
def distance(p: List[Char]): Int = ('r' :: p).sliding(2).map {
  case List(a, b) => waypoints.dropWhile(_ != a).tail.indexOf(b) + 1
}.sum

val program = loadPackets(List("day02.txt")).head.toList
val part1 = distance(program)

val order = 'r' :: program.distinct.filterNot(_ == 'r').permutations.maxBy(distance)
val part2 = distance(order.flatMap(c => program.filter(_ == c)))