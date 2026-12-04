import common.loadPackets
val input = loadPackets(List("day04.txt"))

type Barcode = List[Option[Char]]

def isPrintable(barcode: Barcode, numInstructions: Int) =  {
  val lastBitSize = barcode.length % numInstructions
  val padded = if lastBitSize > 0
  then barcode.concat(LazyList.fill(numInstructions - lastBitSize)(None))
  else barcode
  val bits = padded.grouped(numInstructions).toList
  bits.head.indices.map(index => bits.flatMap(_(index)).distinct)
    .forall(_.size <= 1)
}

def numInstructionsNeeded(barcode: Barcode): Int =
  LazyList.from(1)
  .find(numInstructions => isPrintable(barcode, numInstructions))
  .get

def toBarcode(string: String) = string.map {
  case '?' => None
  case other => Some(other)
}.toList

val part1 = input.map(toBarcode).map(numInstructionsNeeded).sum

val part2 = numInstructionsNeeded(toBarcode(input.mkString("")))