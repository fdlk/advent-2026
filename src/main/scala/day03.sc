import common.loadPackets

val forest = loadPackets(List("day03.txt"))
val size = forest.indices.max + 1

case class Point(x: Int, y: Int) {
  val isOnMap = x >= 0 && x < size && y >= 0 && y < size
  val hasTree = isOnMap && forest(y)(x) == '#'
  def plus(other: Point) = Point(x + other.x, y + other.y)
}

case class Square(x: Int, y: Int, length: Int) {
  val corners = Set(
    Point(x, y),
    Point(x + length, y),
    Point(x, y + length),
    Point(x + length, y + length))
  val isPlanted = corners.forall(_.hasTree)
}

val candidates = for {
  x <- forest.indices
  y <- forest.indices
  length <- 1 to Math.min(size - x - 1, size - y - 1)
} yield Square(x, y, length)

val part1 = candidates.count(_.isPlanted)

val trees = (for {
  x <- forest.indices
  y <- forest.indices
  point = Point(x, y)
  if point.hasTree
} yield point).toList

case class RotatedSquare(from: Point, to: Point) {
  val edge = Point(-(to.y - from.y), to.x - from.x)
  val corners = Set(from, to, from.plus(edge), to.plus(edge))
}

val part2 = trees.combinations(2).map {
  case List(from, to) => RotatedSquare(from, to)
}.map(_.corners)
  .distinct
  .count(_.forall(_.hasTree))