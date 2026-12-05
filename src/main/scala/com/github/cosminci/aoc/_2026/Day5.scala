package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings

import scala.annotation.tailrec

object Day5 {

  sealed trait Op
  private case class Append(x: Int)          extends Op
  private case class Multiply(x: Int)        extends Op
  private case class Divide(x: Int)          extends Op
  private case class Replace(x: Int, y: Int) extends Op
  private case object Octal                  extends Op
  private case object Bksp                   extends Op

  def main(args: Array[String]): Unit = {
    val ops = parseInput(loadInputAsStrings("2026/day5.txt").head)

    println(s"Part 1: ${calculateSumOfReachableNumbersIn3Presses(ops)}")
    println(s"Part 2: ${calculateSumOfReachableNumbersWithMax4Digits(ops)}")
  }

  private def calculateSumOfReachableNumbersIn3Presses(ops: Array[Op]) =
    Iterator.iterate(Set(0))(nums => nums.flatMap(n => ops.map(applyOp(n, _)))).drop(3).next().sum

  private def calculateSumOfReachableNumbersWithMax4Digits(ops: Array[Op]) = {
    @tailrec
    def dfs(frontier: Set[Int], visited: Set[Int]): Int = {
      val next = frontier.flatMap(n => ops.map(applyOp(n, _))).filter(_ < 10000).diff(visited)
      if (next.isEmpty) visited.sum else dfs(frontier = next, visited = visited ++ next)
    }
    dfs(frontier = Set(0), visited = Set.empty)
  }

  private def applyOp(n: Int, op: Op) = op match {
    case Append(x)     => n * 10 + x
    case Multiply(x)   => n * x
    case Divide(x)     => n / x
    case Replace(x, y) => n.toString.replaceAll(x.toString, y.toString).toInt
    case Octal         => Integer.toOctalString(n).toInt
    case Bksp          => n / 10
  }

  private def parseInput(input: String): Array[Op] =
    input.split(' ').map(_.trim).map {
      case s"[*$x]"    => Multiply(x.toInt)
      case s"[/$x]"    => Divide(x.toInt)
      case s"[$x->$y]" => Replace(x.toInt, y.toInt)
      case "[oct]"     => Octal
      case "[bksp]"    => Bksp
      case s"[$x]"     => Append(x.toInt)
    }

}
