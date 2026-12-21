import common.loadPackets

import scala.annotation.tailrec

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

val prettyGlyph = Map(
  '|' -> '│',
  '-' -> '─',
  'F' -> '┌',
  '7' -> '┐',
  'L' -> '└',
  'J' -> '┘',
  '#' -> '▉',
  '.' -> '.'
)

type Strand = Set[(Point, Direction)]

case class Mainboard(glyphs: Map[Point, Char], strands: Vector[Strand]) {
  override def toString: String = ("" +: ys.map(y => xs.map(x => prettyGlyph(glyphs(Point(x, y)))).mkString)).mkString("\n")
  private lazy val damagedCount = glyphs.values.count(_ == '.')
  def determineStrands: Mainboard = {
    val known = points.filter(point => glyphs(point) != '.' && glyphs(point) != '#')

    @tailrec
    def followStrand(
        open: List[Point],
        seen: Set[Point],
        openEnds: Set[(Point, Direction)]
    ): (Set[Point], Set[(Point, Direction)]) = open match {
      case Nil => (seen, openEnds)
      case point :: rest if seen(point) => followStrand(rest, seen, openEnds)
      case point :: rest =>
        val (connectedNeighbors, newOpenEnds) = connects(glyphs(point)).foldLeft((List.empty[Point], Set.empty[(Point, Direction)])) {
          case ((neighbors, ends), direction) =>
            val neighbor = point.neighbor(direction)
            if known(neighbor) && connects(glyphs(neighbor))(opposite(direction)) then
              (neighbor :: neighbors, ends)
            else if neighbor.isOnMap && glyphs(neighbor) == '.' then
              (neighbors, ends + (point -> direction))
            else
              (neighbors, ends)
        }
        followStrand(rest ::: connectedNeighbors, seen + point, openEnds ++ newOpenEnds)
    }

    @tailrec
    def collect(remaining: Set[Point], result: Vector[Strand]): Vector[Strand] =
      if remaining.isEmpty then result
      else {
        val (component, openEnds) = followStrand(List(remaining.head), Set.empty, Set.empty)
        collect(remaining -- component, result :+ openEnds)
      }

    copy(strands = collect(known, Vector.empty))
  }
  def isBlocked(point: Point, direction: Direction): Option[Boolean] = {
    val neighbor = point.neighbor(direction)
    if !neighbor.isOnMap
    then Some(true)
    else glyphs(neighbor) match {
      case '.' => Some(closesPrematureLoopBetween(point, neighbor))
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

  private def attachedStrands(point: Point): Set[Int] = Direction.values.iterator.flatMap { direction =>
    val neighbor = point.neighbor(direction)
    strands.indices.filter { index =>
      strands(index)((neighbor, opposite(direction)))
    }
  }.toSet

  private def closesPrematureLoopBetween(first: Point, second: Point): Boolean =
    attachedStrands(first).exists(attachedStrands(second)) && damagedCount > 2

  def determineGlyph(point: Point): Option[(Point, Char)] =
    if glyphs(point) != '.'
    then None
    else
      val blocked = Direction.values.filter(direction => isBlocked(point, direction).getOrElse(false)).toSet
      val connected = Direction.values.filter(direction => mustConnect(point, direction).getOrElse(false)).toSet
      val available = Direction.values.filterNot(blocked).toSet
      if available.size == 2 then
        connects.find(_._2 == available).map { case (glyph, _) => point -> glyph }
      else if connected.size == 2 then
        connects.find(_._2 == connected).map { case (glyph, _) => point -> glyph }
      else None

  def next = copy(glyphs = glyphs ++ points.flatMap(determineGlyph).toMap).determineStrands
  def totalPrintTime = glyphs.map {
    case (p, g) => basePrintTime.getOrElse(g, 0) * p.positionFactor.toLong
  }.sum
}

val initial = Mainboard(points.map(point => point -> input(point.y)(point.x)).toMap, null).determineStrands
val Some(List(deduced)) = LazyList.iterate(initial)(_.next).sliding(2).map(_.toList.distinct).find(_.size == 1)

deduced.totalPrintTime