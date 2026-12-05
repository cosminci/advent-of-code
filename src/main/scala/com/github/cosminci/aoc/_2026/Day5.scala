package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings

import scala.annotation.tailrec

object Day5 {

  def main(args: Array[String]): Unit = {
    val ops = loadInputAsStrings("2026/day5.txt").head.split(' ').map(_.trim)

    println(s"Part 1: ${calculateSumOfReachableNumbersIn3Presses(ops)}")
    println(s"Part 2: ${calculateSumOfReachableNumbersWithMax4Digits(ops)}")
  }

  private def calculateSumOfReachableNumbersIn3Presses(ops: Array[String]) =
    Iterator.iterate(Set(0))(nums => nums.flatMap(n => ops.map(applyOp(n, _)))).drop(3).next().sum

  private def calculateSumOfReachableNumbersWithMax4Digits(ops: Array[String]) = {
    @tailrec
    def bfs(frontier: Set[Int], visited: Set[Int]): Int = {
      val next = frontier.flatMap(n => ops.map(applyOp(n, _))).filter(_ < 10000).diff(visited)
      if (next.isEmpty) visited.sum else bfs(frontier = next, visited = visited ++ next)
    }
    bfs(frontier = Set(0), visited = Set.empty)
  }

  private def applyOp(n: Int, op: String) = op match {
    case s"[*$x]"    => n * x.toInt
    case s"[/$x]"    => n / x.toInt
    case s"[$x->$y]" => n.toString.replaceAll(x, y).toInt
    case "[oct]"     => Integer.toOctalString(n).toInt
    case "[bksp]"    => n / 10
    case s"[$x]"     => n * 10 + x.toInt
  }

}
