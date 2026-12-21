import common.{Grid, aStarSearch, aStarSearchWithPath, loadPackets}
val input = loadPackets(List("day12.txt"))

val n = 19
//val n = 5
val xs = 0 until n
val ys = 0 until n

enum Direction:
  case Left, Right, Up, Down
enum Exit:
  case Top, Left, Right, Bottom

def opposite(exit: Exit): Exit = exit match {
  case Exit.Top => Exit.Bottom
  case Exit.Bottom => Exit.Top
  case Exit.Left => Exit.Right
  case Exit.Right => Exit.Left
}

case class Point(x: Int, y: Int) {
  def neighbor(direction: Direction) = direction match {
    case Direction.Left => copy(x = x - 1)
    case Direction.Right => copy(x = x + 1)
    case Direction.Up => copy(y = y - 1)
    case Direction.Down => copy(y = y + 1)
  }
  def distanceTo(other: Point): Int = Math.abs(x - other.x) + Math.abs(y - other.y)
  val isOnMap = xs.contains(x) && ys.contains(y)

  def move(exit: Exit): (Exit, Point) = exit match {
    case Exit.Top => (Exit.Bottom, neighbor(Direction.Up))
    case Exit.Bottom => (Exit.Top, neighbor(Direction.Down))
    case Exit.Left => (Exit.Right, neighbor(Direction.Left))
    case Exit.Right => (Exit.Left, neighbor(Direction.Right))
  }
}

def findExit(exit: Exit): Point = exit match {
  case Exit.Top => Point(n / 2, 0)
  case Exit.Bottom => Point(n / 2, n - 1)
  case Exit.Left => Point(0, n / 2)
  case Exit.Right => Point(n - 1, n / 2)
}

case class Mundane(map: List[String]) {
  val glyphs: Map[Point, Char] = xs.flatMap(x => ys.map(y => Point(x, y) -> map(y)(x))).toMap


  def solve(from: Exit, to: Exit): Option[Long] = {
    val start = findExit(from)
    val goal = findExit(to)
    val grid = new Grid[Point] {
      def heuristicDistanceToFinish(from: Point): Long = from.distanceTo(goal)

      def getNeighbours(state: Point): Iterable[Point] =
        Direction.values
          .flatMap(direction => Some(state.neighbor(direction)).filter(_.isOnMap))
          .filter(glyphs(_) != '#')

      def moveCost(from: Point, to: Point): Long = 1
    }
    aStarSearch(start, grid, _ == goal).map(_._1)
  }

  val connections = (for(
                       from <- Exit.values;
      to <- Exit.values;
      if from != to
  )    yield (Set(from, to), solve(from, to)))
    .filter(_._2.isDefined).toMap.view.mapValues(_.get).toMap
}

def parseMundane(lines: List[String]): (Char, Mundane) = {
  val s"Room \"${letter}\":" = lines.head
  val rest = lines.drop(2)
  val (recursive, mundane) = rest.splitAt(n)
  letter.head -> Mundane(mundane.filter(_.nonEmpty))
}

val mundaneRooms = input.grouped(5 + 2 * n).map(parseMundane).toMap
val mundaneConnections = mundaneRooms.view.mapValues(_.connections).toMap

case class Recursive(map: List[String]) {
  val glyphs: Map[Point, Char] = xs.flatMap(x => ys.map(y => Point(x, y) -> map(y)(x))).toMap
  def isOnMap(p: Point) = xs.contains(p.x) && ys.contains(p.y)

  def solve(from: Exit, to: Exit, roomConnections: Map[Char, Map[Set[Exit], Long]]) = {
    val start = findExit(from)
    val goal = findExit(to).move(to)
    val grid = new Grid[(Exit, Point)] {
      def heuristicDistanceToFinish(from: (Exit, Point)): Long = from._2.distanceTo(goal._2) * n - 1

      def getNeighbours(state: (Exit, Point)): Iterable[(Exit, Point)] = state match {
        case (exit, point) => {
          val connections = roomConnections(glyphs(point))
          val exits = connections.keySet.filter(_.contains(exit)).flatten.filterNot(_ == exit)
          exits.map(point.move).filter(next => isOnMap(next._2) || next == goal)
        }
      }

      def moveCost(from: (Exit, Point), to: (Exit, Point)): Long = from match {
        case (exit, point) => {
          val connectionCost = roomConnections(glyphs(point))(Set(exit, opposite(to._1)))
          connectionCost + (if (to == goal) 0 else 1)
        }
      }
    }
    aStarSearch((from, start), grid, _ == goal).map(_._1)
  }

  def connections(roomConnections: Map[Char, Map[Set[Exit], Long]]) = (for(
    from <- Exit.values;
    to <- Exit.values;
    if from != to
  )    yield (Set(from, to), solve(from, to, roomConnections)))
    .filter(_._2.isDefined).toMap.view.mapValues(_.get).toMap
}

def parseRecursive(lines: List[String]): (Char, Recursive) = {
  val s"Room \"${letter}\":" = lines.head
  val rest = lines.drop(2)
  val (recursive, mundane) = rest.splitAt(n)
  letter.head -> Recursive(recursive)
}

val recursives = input.grouped(5 + 2 * n).map(parseRecursive).toMap
val recursiveConnections = (1 to 9).foldLeft(mundaneConnections) { (roomConnections, _) =>
  recursives.view.mapValues(_.connections(roomConnections)).toMap
}

val part1 = recursiveConnections('T')(Set(Exit.Left, Exit.Right))
