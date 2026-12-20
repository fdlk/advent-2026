import common.{Grid, Memo, aStarSearch, loadPackets}

import scala.annotation.tailrec
import scala.collection.parallel.CollectionConverters.*

val input = loadPackets(List("day10.txt"))
type Region = List[String]

@tailrec
def splitIntoRegions(rest: List[String], soFar: List[Region] = Nil): List[Region] =
  val splitIndex = rest.indexWhere(_.isEmpty)
  if splitIndex == -1
  then soFar.reverse
  else
    val (region, nextRest) = rest.splitAt(splitIndex)
    splitIntoRegions(nextRest.tail, region :: soFar)

val regions = splitIntoRegions(input, Nil)
def print(r: Region) = r.mkString("\n")

enum Direction:
  case Left, Right, Up, Down

case class Point(x: Int, y: Int) {
  def neighbor(direction: Direction) = direction match {
    case Direction.Left => copy(x = x - 1)
    case Direction.Right => copy(x = x + 1)
    case Direction.Up => copy(y = y - 1)
    case Direction.Down => copy(y = y + 1)
  }
  def distanceTo(other: Point): Int = Math.abs(x - other.x) + Math.abs(y - other.y)
}

case class Subregion(map: Region) {
  val ys = map.indices
  val xs = map.head.toList.indices
  val glyphs: Map[Point, Char] = xs.flatMap(x => ys.map(y => Point(x, y) -> map(y)(x))).toMap
  val goal = glyphs.find(_._2 == 'S').get._1
  val start = glyphs.find(_._2 == '@').get._1

  def isOnMap(point: Point) = ys.contains(point.y) && xs.contains(point.x)
  val grid = new Grid[Point] {
    def heuristicDistanceToFinish(from: Point): Int = from.distanceTo(goal)

    def getNeighbours(state: Point): Iterable[Point] =
      Direction.values
        .flatMap(direction => Some(state.neighbor(direction)).filter(isOnMap))
        .filter(glyphs(_) != '#')

    def moveCost(from: Point, to: Point): Int = 1
  }

  def _solve(from: Point = start) = {
    val Some((solution, _)) = aStarSearch(from, grid, _ == goal)
    solution
  }
  val solve = Memo(_solve)
}

@tailrec
def splitIntoSubRegions(rest: Region, soFar: List[Subregion] = Nil): List[Subregion] = {
  if !rest.mkString.contains('@')
  then soFar.reverse
  else
    val splitIndex = rest.tail.indexWhere(_.forall(_ == '#'))
    val (region, nextRest) = rest.splitAt(splitIndex + 1)
    splitIntoSubRegions(nextRest, Subregion(region.appended(region.head).transpose.map(_.mkString)) :: soFar)
}

def cost(region: Region) =
  val subregions = splitIntoSubRegions(region.transpose.map(_.mkString))
  subregions.map(subregion => subregion._solve()).sum

val part1 = regions.map(cost).map(_.toLong).product

def solveRegion(region: Region) = {
  val subregions = splitIntoSubRegions(region.transpose.map(_.mkString))

  val grid = new Grid[List[Point]] {
    def heuristicDistanceToFinish(bots: List[Point]): Int =
      subregions.zip(bots).map {
        case (subregion, bot) => subregion.solve(bot)
      }.max

    def getNeighbours(bots: List[Point]): Iterable[List[Point]] =
      Direction.values.map(direction =>
        subregions.zip(bots).map {
          case (subregion, bot) =>
            Some(bot.neighbor(direction))
              .filter(subregion.isOnMap)
              .filter(subregion.glyphs(_) != '#')
              .getOrElse(bot)
        }
      )

    def moveCost(from: List[Point], to: List[Point]): Int = 1
  }

  val Some(solution, _) = aStarSearch(subregions.map(_.start), grid,
    (bots: List[Point]) => subregions.zip(bots).forall {
      case (subregion, bot) => subregion.goal == bot
    })
  solution
}

regions.par.map(solveRegion).product
