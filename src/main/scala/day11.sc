import common.loadPackets

import scala.annotation.tailrec

val input = loadPackets(List("day11.txt"))

def check(guard: String): Long => Boolean = guard match {
  case s"acc > ${threshold}" =>
    val limit = threshold.toLong
    acc => acc > limit
  case s"acc < ${threshold}" =>
    val limit = threshold.toLong
    acc => acc < limit
}

@tailrec
def execute(acc: Long, line: String): Long = line match {
  case s"${instruction} if ${guard}" => if check(guard)(acc) then execute(acc, instruction) else acc
  case s"acc = acc + ${x}" => acc + x.toLong
  case s"acc = ${x} - acc" => x.toLong - acc
}

val part1 = input.foldLeft(2026L)(execute)

case class Interval(lo: Long, hi: Long)

def merge(intervals: Iterable[Interval]): Vector[Interval] =
  intervals.toVector.sortBy(_.lo).foldLeft(Vector.empty[Interval]) {
    case (merged, interval) =>
      merged.lastOption match {
        case Some(last) if interval.lo <= last.hi + 1 =>
          merged.init :+ Interval(last.lo, last.hi.max(interval.hi))
        case _ => merged :+ interval
      }
  }

def restrict(intervals: Iterable[Interval], guard: String, satisfied: Boolean): Vector[Interval] = {
  val (operator, threshold) = guard match {
    case s"acc > ${value}" => (">", value.toLong)
    case s"acc < ${value}" => ("<", value.toLong)
  }
  merge(intervals.flatMap { interval =>
    val (lo, hi) = (operator, satisfied) match {
      case (">", true) => (interval.lo.max(threshold + 1), interval.hi)
      case (">", false) => (interval.lo, interval.hi.min(threshold))
      case ("<", true) => (interval.lo, interval.hi.min(threshold - 1))
      case ("<", false) => (interval.lo.max(threshold), interval.hi)
    }
    Option.when(lo <= hi)(Interval(lo, hi))
  })
}

def inverse(intervals: Iterable[Interval], instruction: String): Vector[Interval] = {
  val transformed = instruction match {
    case s"acc = acc + ${value}" =>
      val amount = value.toLong
      intervals.map(interval => Interval(interval.lo - amount, interval.hi - amount))
    case s"acc = ${value} - acc" =>
      val constant = value.toLong
      intervals.map(interval => Interval(constant - interval.hi, constant - interval.lo))
  }
  merge(transformed)
}

def comeFrom(intervals: Vector[Interval], line: String): Vector[Interval] = line match {
  case s"${instruction} if ${guard}" =>
    val skipped = restrict(intervals, guard, satisfied = false)
    val executed = restrict(inverse(intervals, instruction), guard, satisfied = true)
    merge(skipped ++ executed)
  case _ => inverse(intervals, line)
}

val part2 = input.reverse.foldLeft(Vector(Interval(2026, 2026): Interval))(comeFrom).map(interval => interval.hi - interval.lo + 1).sum