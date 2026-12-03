import common.loadPackets

val forest = loadPackets(List("day03.txt"))
val size = forest.indices.max + 1

case class Point(x: Int, y: Int) {
  val hasTree = forest(y)(x) == '#'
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
  x <- forest.indices;
  y <- forest.indices;
  length <- 1 to Math.min(size - x - 1, size - y- 1)
} yield Square(x, y, length)

val part1 = candidates.count(_.isPlanted)


