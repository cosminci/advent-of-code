package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings

object Day3 {

  def main(args: Array[String]): Unit = {
    val map = loadInputAsStrings("2026/day3.txt")

    println(s"Part 1: ${countSquares(map, countFn = countAxisAlignedSquares)}")
    println(s"Part 2: ${countSquares(map, countFn = countRotatedSquares)}")
  }

  private def countSquares(map: Seq[String], countFn: (Int, Int, Seq[String]) => Int) =
    (0 until map.length - 1).foldLeft(0) { (acc, x) =>
      (0 until map.length - 1).foldLeft(acc) { (acc, y) =>
        if (map(x)(y) == '#') acc + countFn(x, y, map)
        else acc
      }
    }

  private def countAxisAlignedSquares(x: Int, y: Int, map: Seq[String]) =
    (1 until map.length - x.max(y)).count { i =>
      Seq((x + i, y), (x, y + i), (x + i, y + i)).forall { case (x1, y1) => map(x1)(y1) == '#' }
    }

  private def countRotatedSquares(x: Int, y: Int, map: Seq[String]) = {
    val maxDown = y.min(map.length - 1 - x - 1)
    (0 to maxDown).foldLeft(0) { (acc, down) =>
      val maxRight = (map.length - y).min(map.length - x - down)
      acc + (1 until maxRight).count { right =>
        map(x + down)(y + right) == '#' &&
        map(x + right)(y - down) == '#' &&
        map(x + down + right)(y + right - down) == '#'
      }
    }
  }

}
