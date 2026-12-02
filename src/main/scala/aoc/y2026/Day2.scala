package aoc.y2026

object Day2:
  def solve(input: String): Int =
    def indexOf(ch: Char, cur: Int) =
      val shift = ch match
        case 'r' => 0
        case 'o' => 1
        case 'y' => 2
        case 'g' => 3
        case 'b' => 4
        case 'v' => 5

      val next = (shift - (cur % 6) + 6) % 6
      if next < 0 then cur + next + 6
      else cur + next
    val cursors = input.scanLeft(0)((cur, ins) => indexOf(ins, cur + 1))
    cursors
      .zip(cursors.tail)
      .map((fst, snd) => snd - fst)
      .sum

  def solve2(input: String): Int =
    val instructionSet = input
      .map:
        case 'r' => 0
        case 'o' => 1
        case 'y' => 2
        case 'g' => 3
        case 'b' => 4
        case 'v' => 5
      .groupMapReduce(identity)(_ => 1)(_ + _)

    val cursors = Iterator
      .iterate(0 -> instructionSet): (cur, instructionSet) =>
        val charAt = cur % 6
        (charAt + 6 until charAt by -1)
          .find(i => instructionSet.contains(i % 6))
          .match
            case Some(i) =>
              val j       = i % 6
              val nextCur = cur + (i - charAt)
              nextCur -> instructionSet.updatedWith(j):
                case Some(n) if n > 1 => Some(n - 1)
                case _    => None
            case None => -1 -> instructionSet
      .map(_(0))
      .takeWhile(0 <= _)
      .toVector

    cursors
      .zip(cursors.tail)
      .map((fst, snd) => snd - fst)
      .sum

  val input =
    "yrogyrrgyorvgoyoogyygvgoyggggyovogogggryygyggyygvygoorgrovvvrgrgggyoryygovogoogggyygooyyrgoyogroryooogggorgrooygvgooooggvoyogvvrooygyggyygyovoyrryogvrgrrvvggrryyoyoyggoooggogyygvgygyggryggoyoyyrgvoyyyyggyvrvggygggrooogrrryrgoryyrrryyvogggogggvgoogroyyyyrgoryooyyyoogvrgroyryoyyoyrryyogooyvyoogrgygggyogyvyogoyrrgyvogyggorvvvgyorogyvrrgrgogyovryggyvvyvygroryvyrygogvgvvgggrygroogoogrgogyrvyvogrvyogrgyrgggyyroorygoorygyoygoorygrvrogrrggrrvryoggrvyovgrooyoogoryryrroryggogyygoovyyggrrggvyggrrrorgrrvgovrgrrgyryyoyvogyyrggvygoroogvgvyvgvvyogoyrrygyygyrogyogggoyvyooryorovyoggovrooovgyyooyryooyygyygoyvyrrogrggyoroorvgogogyrovvooorgyyrrgvggooryyrrrorogroogvoroyovroggogogygrygooggryogvrgggryyvyooooryrgyyrrorrgrogvrgyrogyoryyvogvovogvoooroorrygrvogyorogyooyroyggrogygvgryrororvgygyygyrgyvryrrgryyyyvgrvoyryvggyooyyvvyroyygvgggoryyrrgoyrvovyryggoroygvyrogoyogvvoygrgvvrggovggrgogggogooorggogygvvyrgvgvyrgrgyoggyvgvyooooggooroyooyyvgrovrgyyoyoovrygvogyorrgoggyyyvgyyyvvoyoyrovyyrvygrogooogyyyrrvygogrvgyoooyygvgoygoyrrggroyvgggggygoggro"
