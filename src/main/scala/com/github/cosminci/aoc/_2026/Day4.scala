package com.github.cosminci.aoc._2026

import cats.syntax.either._
import cats.syntax.foldable._
import com.github.cosminci.aoc.utils.loadInputAsStrings

import scala.annotation.tailrec

object Day4 {

  def main(args: Array[String]): Unit = {
    val barcodes = loadInputAsStrings("2026/day4.txt")

    println(s"Part 1: ${barcodes.map(findMinRequiredCost).sum}")
    println(s"Part 2: ${findMinRequiredCost(barcodes.mkString)}")
  }

  private def findMinRequiredCost(barcode: String) = {
    @tailrec
    def dfs(i: Int): Int =
      if (i == barcode.length) i
      else {
        val periodIndexedBarcode = LazyList.from(barcode.zip(Iterator.continually(1 to i).flatten))
        val noMismatchedPositions = periodIndexedBarcode.foldM(Map.empty[Int, Char]) { case (acc, (char, j)) =>
          if (char == '?') acc.asRight
          else if (acc.get(j).exists(_ != char)) ().asLeft
          else acc.updated(j, char).asRight
        }
        if (noMismatchedPositions.isRight) i else dfs(i + 1)
      }
    dfs(i = 1)
  }

}
