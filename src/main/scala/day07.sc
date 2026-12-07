import common.loadPackets
import org.ejml.data.DMatrixRMaj
import org.ejml.dense.row.CommonOps_DDRM

import scala.annotation.tailrec

val rules = loadPackets(List("day07.txt"))

case class Point(x: Int, y: Int) {
  def plus(p: Point): Point = Point(x + p.x, y + p.y)
  def betweenThisAnd(p: Point): Point = Point((x + p.x) / 2, (y + p.y) / 2)
}

case object Points {
  def parse(point: String): Point = point.split(",").toList match {
    case List(x, y) => Point(x.toInt, y.toInt)
  }
}

@tailrec
def deduce(facts: Map[String, Point]): Map[String, Point] = {
  val known = facts.keySet
  val newFacts: Map[String, Point] = rules.flatMap {
    case s"${point} is at ${location}" if !known(point) => Some(point -> Points.parse(location))
    case s"${point} is ${diff} from ${offset}" if !known(point) && known(offset) => Some(point -> facts(offset).plus(Points.parse(diff)))
    case s"${point} is between ${a} and ${b}" if !known(point) && known(a) && known(b) => Some(point -> facts(a).betweenThisAnd(facts(b)))
    case _ => None
  }.toMap
  if (newFacts.isEmpty) facts
  else deduce(facts ++ newFacts)
}

val locations = deduce(Map())
val part1 = locations("SHOVEL")

def getLabels(rule: String): Set[String] = rule match {
  case s"${point} is at ${location}" => Set(point)
  case s"${point} is ${diff} from ${offset}" => Set(point, offset)
  case s"${point} is between ${a} and ${b}" => Set(point, a, b)
}

val mentions = rules.map(getLabels)

val labels = mentions.flatten.distinct.sorted
val n = labels.size

val Ax = new DMatrixRMaj(rules.size, n + 1)
val Ay = new DMatrixRMaj(rules.size, n + 1)

rules.zipWithIndex.foreach {
  case (s"${point} is at ${location}", i) =>
    // 1 * point = location
    val Point(x, y) = Points.parse(location)
    Ax.set(i, labels.indexOf(point), 1)
    Ax.set(i, n, x)
    Ay.set(i, labels.indexOf(point), 1)
    Ay.set(i, n, y)
  case (s"${point} is ${diff} from ${offset}", i) if labels.contains(point) && labels.contains(offset) =>
    // 1 * point + -1 * offset = diff
    val Point(x, y) = Points.parse(diff)
    Ax.set(i, labels.indexOf(point), 1)
    Ax.set(i, labels.indexOf(offset), -1)
    Ax.set(i, n, x)
    Ay.set(i, labels.indexOf(point), 1)
    Ay.set(i, labels.indexOf(offset), -1)
    Ay.set(i, n, y)
  case (s"${point} is between ${a} and ${b}", i) if labels.contains(point) && labels.contains(a) && labels.contains(b) =>
    // -2 * point + 1*a + 1*b = 0
    Ax.set(i, labels.indexOf(point), -2)
    Ax.set(i, labels.indexOf(a), 1)
    Ax.set(i, labels.indexOf(b), 1)
    Ay.set(i, labels.indexOf(point), -2)
    Ay.set(i, labels.indexOf(a), 1)
    Ay.set(i, labels.indexOf(b), 1)
}

val j = labels.indexOf("X")

/** Reduces [A | b] to RREF and returns the target coordinate. */
def coordinate(augmented: DMatrixRMaj, j: Int): Long = {
  val reduced = CommonOps_DDRM.rref(augmented, n, null)
  val tolerance = 1e-8
  var targetRow = 0
  for (r <- 0 until augmented.numRows) {
    var leadingColumn = 0
    while (leadingColumn < n && math.abs(reduced.get(r, leadingColumn)) <= tolerance) {
      leadingColumn += 1
    }
    if (leadingColumn == j) targetRow = r
  }
  Math.round(reduced.get(targetRow, n))
}

val part2 = (
  coordinate(Ax, j),
  coordinate(Ay, j)
)