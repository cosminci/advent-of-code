package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings

import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.chaining.scalaUtilChainingOps

object Day8 {

  def main(args: Array[String]): Unit = {
    val (seed, start, length) = parseInput(loadInputAsStrings("2026/day8.txt"))

    println(s"Part 1: ${findPassword(seed, start, length)}")
    println(s"Part 2: ${findPasswordByStringNecromancy(seed, 100_000_000_000_000L + start, length)}")
  }

  private def findPassword(seed: String, start: Int, length: Int) = {
    Iterator
      .iterate((seed, 0)) { case (s, i) => (s"$s${s.substring(i, 2 * i + 1).reverse}", i + 1) }
      .dropWhile { case (s, _) => s.length < start + length }.next()
      .pipe { case (s, _) => s.substring(start - 1, start + length - 1) }
  }

  private def findPasswordByStringNecromancy(seed: String, start: Long, length: Int) = {
    val mem = mutable.Map.empty[Long, Char]
    @tailrec
    def findBlock(targetIndex: Long, blockStart: Long = seed.length, blockLength: Long = 1): (Long, Long) =
      if (targetIndex < blockStart + blockLength) (blockStart, blockLength)
      else findBlock(targetIndex, blockStart + blockLength, blockLength + 1)

    def resolve(targetIndex: Long): Char = mem.getOrElseUpdate(targetIndex, {
      if (targetIndex < seed.length) seed(targetIndex.toInt)
      else {
        val (blockStart, blockLength) = findBlock(targetIndex)
        val blockSourceStart          = blockLength - 1
        val blockSourceEnd            = blockSourceStart + blockLength - 1
        val offsetInBlock             = targetIndex - blockStart
        resolve(blockSourceEnd - offsetInBlock)
      }
    })
    (start - 1 until start + length - 1).map(resolve).mkString
  }

  private def parseInput(lines: Seq[String]) = {
    val seed   = lines.head match { case s"Seed: $seed" => seed }
    val start  = lines(1) match { case s"Password start: $start" => start.toInt }
    val length = lines(2) match { case s"Password length: $length" => length.toInt }
    (seed, start, length)
  }

}
