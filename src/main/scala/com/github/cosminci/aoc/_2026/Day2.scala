package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings

import scala.annotation.tailrec

object Day2 {

  def main(args: Array[String]): Unit = {
    val instructions = loadInputAsStrings("2026/day2.txt").head

    println(s"Part 1: ${calculateTravelDistance(instructions)}")
    println(s"Part 2: ${calculateMaxTravelDistance(instructions)}")
  }

  private val indices = "roygbv".zipWithIndex.toMap

  private def calculateTravelDistance(instructions: String) = {
    val steps = indices('r') +: instructions.map(indices)
    steps.sliding(2).map { case Seq(from, to) => calculateStepsMoved(from, to) }.sum
  }

  private def calculateMaxTravelDistance(instructionsString: String) = {
    val instructions = instructionsString.map(indices).groupMapReduce(identity)(_ => 1)(_ + _)

    @tailrec
    def loop(pos: Int, distance: Int, instructions: Map[Int, Int]): Int =
      if (instructions.isEmpty) distance
      else {
        val nextPos               = instructions.keys.maxBy(nextPos => calculateStepsMoved(pos, nextPos))
        val remainingInstructions = instructions.updatedWith(nextPos)(_.filter(_ > 1).map(_ - 1))
        loop(nextPos, distance + calculateStepsMoved(from = pos, to = nextPos), remainingInstructions)
      }

    loop(pos = 0, distance = 0, instructions)
  }

  private def calculateStepsMoved(from: Int, to: Int) =
    1 + math.floorMod(to - from - 1, indices.size)

}
