import common.loadPackets

import scala.annotation.tailrec

type Seed = List[Char]
val (initialSeed: Seed, passwordIndices) = loadPackets(List("day08.txt")) match
  case List(s"Seed: ${seed}", s"Password start: ${start}", s"Password length: ${length}") =>
    (seed.toList, start.toInt - 1 until start.toInt - 1 + length.toInt)

def step(seed: Seed, n: Int = 1): Seed = seed ::: seed.slice(n - 1, 2 * n - 1).reverse

val iterations = LazyList.from(1).scanLeft(initialSeed)(step)
val Some(expanded) = iterations.find(_.length > passwordIndices.max)
val part1 = expanded.slice(passwordIndices.start, passwordIndices.end).mkString

def lengthAtIteration(n: Int): Long = initialSeed.length + n.toLong * (n.toLong-1) / 2

// zero-indexed indices
case class Step(n: Int) {
  val sourceStart = n - 1
  val sourceEnd = 2 * n - 2
  val targetStart = lengthAtIteration(n + 1) - n
  val targetEnd = lengthAtIteration(n + 1) - 1
  def sourceOfIndex(i: Long): Option[Long] =
    if i >= targetStart && i <= targetEnd
    then Some(sourceStart + targetEnd - i)
    else None
  val beschrijving = s"Hij pakt in Step ${n} de ${n} indices [${sourceStart}, ${sourceEnd}] en zet ze achterstevoren op [${targetStart}, ${targetEnd}]"
}

@tailrec
def zoekStep(targetIndex: Long, nLow: Int = 0, nHigh: Int = 99999999): Option[Int] = (nLow + nHigh) / 2 match {
  case _ if nHigh < nLow => None
  case mid if Step(mid).targetStart > targetIndex => zoekStep(targetIndex, nLow, mid - 1)
  case mid if Step(mid).targetEnd < targetIndex => zoekStep(targetIndex, mid + 1, nHigh)
  case mid => Some(mid)
}

@tailrec
def findCharAt(index: Long): Char =
  if index < expanded.length
  then expanded(index.toInt)
  else
    val Some(n) = zoekStep(index)
    val Some(sourceIndex) = Step(n).sourceOfIndex(index)
    findCharAt(sourceIndex)

val offset = 100000000000000L
val part2 = passwordIndices.map(index => findCharAt(offset + index)).mkString