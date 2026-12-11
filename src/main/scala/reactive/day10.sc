import common.{loadPackets, Grid, Memo, aStarSearch}

import scala.annotation.tailrec

val input = loadPackets(List("day10.txt"))

input.indexWhere(_.isEmpty)

type Region = List[String]
type Subregion = List[String]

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

@tailrec
def splitIntoSubRegions(rest: Region, soFar: List[Subregion] = Nil): List[Subregion] = {
  if !rest.mkString.contains('@')
  then soFar.reverse
  else
    val splitIndex = rest.tail.indexWhere(_.forall(_ == '#'))
    val (region, nextRest) = rest.splitAt(splitIndex + 1)
    splitIntoSubRegions(nextRest, region.appended(region.head).transpose.map(_.mkString) :: soFar)
}

enum Direction:
  case Left, Right, Up, Down

def solve(subregion: Subregion) = {
  val ys = subregion.indices
  val xs = subregion.head.toList.indices

  case class Point(x: Int, y: Int) {
    def neighbor(direction: Direction) = direction match {
      case Direction.Left => copy(x = x - 1)
      case Direction.Right => copy(x = x + 1)
      case Direction.Up => copy(y = y - 1)
      case Direction.Down => copy(y = y + 1)
    }
    def distanceTo(other: Point): Int = Math.abs(x - other.x) + Math.abs(y - other.y)
    val isOnMap = ys.contains(y) && xs.contains(x)
  }

  val glyphs:Map[Point, Char] = xs.flatMap(x => ys.map(y => Point(x, y) -> subregion(y)(x))).toMap
  val goal = glyphs.find(_._2 == 'S').get._1
  val start = glyphs.find(_._2 == '@').get._1

  val grid = new Grid[Point] {
    def heuristicDistanceToFinish(from: Point): Int = from.distanceTo(goal)

    def getNeighbours(state: Point): Iterable[Point] =
      Direction.values.flatMap(direction => Some(state.neighbor(direction))
        .filter(_.isOnMap))
        .filter(glyphs(_) != '#')

    def moveCost(from: Point, to: Point): Int = 1
  }

  val Some((solution, _)) = aStarSearch(start, grid, _ == goal)
  solution
}

def cost(region: Region) =
  val subregions = splitIntoSubRegions(region.transpose.map(_.mkString))
  subregions.map(solve).sum

val part1 = regions.map(cost).map(_.toLong).product
