package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsInts

object Day1 {

  def main(args: Array[String]): Unit = {
    val ids = loadInputAsInts("2026/day1.txt")

    println(s"Part 1: ${findThreeMostCommonIDs(ids, orderFn = x => -x)}")
    println(s"Part 1: ${findThreeMostCommonIDs(ids, orderFn = x => x)}")
  }

  private def findThreeMostCommonIDs(ids: Seq[Int], orderFn: Int => Int) =
    ids.groupMapReduce(identity)(_ => 1)(_ + _).toList
      .sortBy { case (_, count) => orderFn(count) }
      .take(3)
      .map { case (id, _) => id }
      .product

}
