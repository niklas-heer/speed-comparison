def computePi(rounds: Int): Double = {
  val end = rounds + 2
  var pi = 1.0
  var i = 2
  while (i < end) {
    val x = -1.0 + 2.0 * (i & 1)
    pi += x / (2 * i - 1)
    i += 1
  }
  pi * 4.0
}

@main
def main(): Unit = {
  val source = scala.io.Source.fromFile("rounds.txt")
  val rounds = try source.getLines().next().trim.toInt finally source.close()
  println(java.lang.String.format(java.util.Locale.ROOT, "%.16f", java.lang.Double.valueOf(computePi(rounds))))
}
