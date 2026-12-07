import common.loadPackets
import org.la4j.linear.{GaussianSolver, LeastSquaresSolver}
import org.la4j.matrix.DenseMatrix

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

//@tailrec
//def relatedTo(labels: Set[String]): Set[String] = {
//  val next = labels ++ mentions.filter(x => x.exists(labels)).flatten
//  if next == labels
//  then labels
//  else relatedTo(next)
//}
//
//val relevanteLabels = relatedTo(Set("X"))


val labels = mentions.flatten.distinct.sorted
val n = labels.size
rules.size

val matrixx = DenseMatrix.zero(rules.size, n)
val matrixy = DenseMatrix.zero(rules.size, n)

val vectorx = DenseMatrix.zero(rules.size, 1)
val vectory = DenseMatrix.zero(rules.size, 1)

rules.zipWithIndex.foreach {
  case (s"${point} is at ${location}", i) =>
    // 1 * point = location
    val Point(x, y) = Points.parse(location)
    matrixx.set(i, labels.indexOf(point), 1)
    vectorx.set(i, 0, x)
    matrixy.set(i, labels.indexOf(point), 1)
    vectory.set(i, 0, y)
  case (s"${point} is ${diff} from ${offset}", i) if labels.contains(point) && labels.contains(offset) =>
    // 1 * point + -1 * offset = diff
    val Point(x, y) = Points.parse(diff)
    matrixx.set(i, labels.indexOf(point), 1)
    matrixx.set(i, labels.indexOf(offset), -1)
    vectorx.set(i, 0, x)
    matrixy.set(i, labels.indexOf(point), 1)
    matrixy.set(i, labels.indexOf(offset), -1)
    vectory.set(i, 0, y)
  case (s"${point} is between ${a} and ${b}", i) if labels.contains(point) && labels.contains(a) && labels.contains(b) =>
    // -2 * point + 1*a + 1*b = 0
    matrixx.set(i, labels.indexOf(point), -2)
    matrixx.set(i, labels.indexOf(a), 1)
    matrixx.set(i, labels.indexOf(b), 1)
    matrixy.set(i, labels.indexOf(point), -2)
    matrixy.set(i, labels.indexOf(a), 1)
    matrixy.set(i, labels.indexOf(b), 1)
}

val solverx = new LeastSquaresSolver(matrixx)
val solx = solverx.solve(vectorx.getColumn(0))
//
val solvery = new LeastSquaresSolver(matrixy)
val soly = solvery.solve(vectory.getColumn(0))