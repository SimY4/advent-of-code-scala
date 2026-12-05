package aoc.y2026

object Day5:
  private def parse(input: String): Array[Int => Int] =
    input
      .split(" ")
      .map:
        case "[oct]"         => acc => acc.toOctalString.toInt
        case "[bksp]"        => acc => acc / 10
        case s"[*$n]"        => acc => acc * n.toInt
        case s"[/$n]"        => acc => acc / n.toInt
        case s"[$from->$to]" => acc => acc.toString.replace(from, to).toInt
        case s"[$n]"         => acc => acc * 10 + n.toInt

  def solve(input: String): Int =
    val buttons = parse(input)

    (for
      b1 <- buttons
      n1 = b1(0).toInt
      b2 <- buttons
      n2 = List(b1, b2).foldRight(0)(_(_))
      b3 <- buttons
      n3 = List(b1, b2, b3).foldRight(0)(_(_))
      n <- List(n1, n2, n3)
    yield n).toSet.sum

  def solve2(input: String): Long =
    val buttons = parse(input)

    def loop(acc: Set[Int], seen: Set[Int] = Set.empty): Long =
      if acc.isEmpty then seen.toSeq.map(_.toLong).sum
      else
        val next = for
          a <- acc
          b <- buttons
          n = b(a)
          if n < 10000
        yield n
        val nextSeen = seen | acc
        loop(next diff nextSeen, nextSeen)

    loop(Set(0))

  val input: String = "[1->9] [5] [/3] [0->1] [oct] [9] [*7] [bksp] [*9]"
