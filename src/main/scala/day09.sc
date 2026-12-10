import common.loadPackets

val input = loadPackets(List("day09.txt"))
val ys = input.indices
val xs = input.head.indices

enum Direction:
  case Left, Right, Above, Below

val opposite = Map(
  Direction.Left -> Direction.Right,
  Direction.Right -> Direction.Left,
  Direction.Above -> Direction.Below,
  Direction.Below -> Direction.Above
)

case class Point(x: Int, y: Int) {
  def neighbor(direction: Direction) = direction match {
    case Direction.Left => copy(x = x - 1)
    case Direction.Right => copy(x = x + 1)
    case Direction.Above => copy(y = y - 1)
    case Direction.Below => copy(y = y + 1)
  }
  val isOnMap = ys.contains(y) && xs.contains(x)
  def positionFactor: Int = 1 + y + 1000 * x
}

val points = ys.flatMap(y => xs.map(x => Point(x,y))).toSet

val connects = Map(
  '#' -> Set(),
  '|' -> Set(Direction.Above, Direction.Below),
  '-' -> Set(Direction.Left, Direction.Right),
  'F' -> Set(Direction.Below, Direction.Right),
  '7' -> Set(Direction.Below, Direction.Left),
  'L' -> Set(Direction.Above, Direction.Right),
  'J' -> Set(Direction.Above, Direction.Left)
)

val basePrintTime = Map(
  '|' -> 2,
  '-' -> 3,
  'F' -> 5,
  '7' -> 7,
  'L' -> 11,
  'J' -> 13
)

case class Mainboard(glyphs: Map[Point, Char]) {
  override def toString: String = ("" +: ys.map(y => xs.map(x => glyphs(Point(x, y))).mkString)).mkString("\n")
  def isBlocked(point: Point, direction: Direction): Option[Boolean] = {
    val neighbor = point.neighbor(direction)
    if !neighbor.isOnMap
    then Some(true)
    else glyphs(neighbor) match {
      case '.' => None
      case g => Some(!connects(g)(opposite(direction)))
    }
  }
  def mustConnect(point: Point, direction: Direction): Option[Boolean] = {
    val neighbor = point.neighbor(direction)
    if !neighbor.isOnMap
    then Some(false)
    else glyphs(neighbor) match {
      case '.' => None
      case '#' => Some(false)
      case g => Some(connects(g)(opposite(direction)))
    }
  }
  def determineGlyph(p: Point): Option[(Point, Char)] =
    if glyphs(p) != '.'
    then None
    else
      val blocked = Direction.values.filter(d => isBlocked(p, d).getOrElse(false)).toSet
      val connected = Direction.values.filter(d => mustConnect(p, d).getOrElse(false)).toSet
      val unblocked = Direction.values.filterNot(blocked).toSet
      val mustconnected = Direction.values.filter(connected).toSet
      if unblocked.size == 2 then
        connects.find(p => p._2 == unblocked).map(p -> _._1)
      else if mustconnected.size == 2 then
        connects.find(p => p._2 == mustconnected).map(p -> _._1)
      else None

  def next = copy(glyphs = glyphs ++ points.flatMap(determineGlyph).toMap)
  def totalPrintTime = glyphs.map {
    case (p, g) => basePrintTime.getOrElse(g, 0) * p.positionFactor.toLong
  }.sum
}

val initial = Mainboard(points.map(point => point -> input(point.y)(point.x)).toMap)
val Some(List(deduced)) = LazyList.iterate(initial)(_.next).sliding(2).map(_.toList.distinct).find(_.size == 1)

deduced.totalPrintTime