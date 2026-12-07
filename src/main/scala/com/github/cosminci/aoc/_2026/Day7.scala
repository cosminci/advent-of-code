package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings
import com.microsoft.z3._

import scala.util.Using
import scala.util.chaining.scalaUtilChainingOps

object Day7 {

  def main(args: Array[String]): Unit = {
    val instructions = loadInputAsStrings("2026/day7.txt")

    println(s"Part 1: ${findCoordinates(instructions, dest = "SHOVEL")}")
    println(s"Part 2: ${findCoordinates(instructions, dest = "X")}")
  }

  private def findCoordinates(instructions: Seq[String], dest: String) =
    Using.resource(new Context()) { c =>
      val solver         = c.mkSolver()
      def x(pos: String) = c.mkRealConst(s"${pos}_x")
      def y(pos: String) = c.mkRealConst(s"${pos}_y")

      instructions.foreach {
        case s"$dst is at $px,$py" =>
          solver.add(c.mkEq(x(dst), c.mkReal(px.toInt)))
          solver.add(c.mkEq(y(dst), c.mkReal(py.toInt)))
        case s"$dst is $dx,$dy from $src" =>
          solver.add(c.mkEq(x(dst), c.mkAdd(x(src), c.mkReal(dx.toInt))))
          solver.add(c.mkEq(y(dst), c.mkAdd(y(src), c.mkReal(dy.toInt))))
        case s"$dst is between $a and $b" =>
          solver.add(c.mkEq(c.mkMul(c.mkReal(2), x(dst)), c.mkAdd(x(a), x(b))))
          solver.add(c.mkEq(c.mkMul(c.mkReal(2), y(dst)), c.mkAdd(y(a), y(b))))
      }

      val model = solver.tap(_.check()).getModel
      (model.getConstInterp(x(dest)), model.getConstInterp(y(dest))).toString
    }

}
