import common.loadPackets
val input = loadPackets(List("day04.txt"))

type Barcode = List[Option[Char]]

def isPrintable(barcode: Barcode, numInstructions: Int) =  {
  val remainder = barcode.length % numInstructions
  val padded =
    if remainder > 0
    then barcode ++ LazyList.fill(numInstructions - remainder)(None)
    else barcode

  padded.grouped(numInstructions).toList.transpose.forall(_.flatten.distinct.size <= 1)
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