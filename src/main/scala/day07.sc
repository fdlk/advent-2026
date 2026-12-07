import common.loadPackets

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
