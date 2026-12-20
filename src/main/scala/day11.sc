import common.{loadPackets}

val input = loadPackets(List("day11.txt"))

def execute(acc: Long, line: String): Long = line match {
  case s"${instruction} if acc > ${threshold}" => if acc > threshold.toLong then execute(acc, instruction) else acc
  case s"${instruction} if acc < ${threshold}" => if acc < threshold.toLong then execute(acc, instruction) else acc
  case s"acc = acc + ${x}" => acc + x.toLong
  case s"acc = ${x} - acc" => x.toLong - acc
}

input.foldLeft(2026L)(execute)