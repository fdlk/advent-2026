import common.loadPackets

type Seed = List[Char]
val (initialSeed: Seed, passwordIndices) = loadPackets(List("day08.txt")) match {
  case List(s"Seed: ${seed}", s"Password start: ${start}", s"Password length: ${length}") =>
    (seed.toList, start.toInt - 1 until start.toInt - 1 + length.toInt)
}

def step(seed: Seed, n: Int = 1): Seed = seed ::: seed.slice(n - 1, 2 * n - 1).reverse

val iterations = LazyList.from(1).scanLeft(initialSeed)(step)
iterations.map(_.mkString).take(4).toList
val Some(expanded) = iterations.find(_.length > passwordIndices.max)

expanded.slice(passwordIndices.start, passwordIndices.end).mkString