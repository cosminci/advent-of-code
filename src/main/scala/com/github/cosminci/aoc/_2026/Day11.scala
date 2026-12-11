package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings

object Day11 {

  def main(args: Array[String]): Unit = {
    val ops = loadInputAsStrings("2026/day11.txt").map(_.drop(6))

    println(s"Part 1: ${findLocationId(ops)}")
    println(s"Part 2: ${countPossibleLocationIds(ops)}")
  }

  private def findLocationId(ops: Seq[String]): Long =
    ops.foldLeft(2026L) {
      case (acc, s"acc + $x if acc < $y") => if (acc >= y.toLong) acc else acc + x.toLong
      case (acc, s"acc + $x if acc > $y") => if (acc <= y.toLong) acc else acc + x.toLong
      case (acc, s"acc + $x")             => acc + x.toLong
      case (acc, s"$x - acc if acc < $y") => if (acc >= y.toLong) acc else x.toLong - acc
      case (acc, s"$x - acc if acc > $y") => if (acc <= y.toLong) acc else x.toLong - acc
      case (acc, s"$x - acc")             => x.toLong - acc
    }

  final case class Interval(l: Long, r: Long) {
    def shiftBy(n: Long): Interval = Interval(l + n, r + n)
    def reflect(n: Long): Interval = Interval(n - r, n - l)
    def intersect(other: Interval): Option[Interval] = {
      val (newL, newR) = (l.max(other.l), r.min(other.r))
      Option.when(newL <= newR)(Interval(newL, newR))
    }
  }
  private def atLeast(n: Long): Interval = Interval(n, Long.MaxValue)
  private def atMost(n: Long): Interval  = Interval(Long.MinValue, n)

  private def countPossibleLocationIds(ops: Seq[String]): Long = {
    val intervals = ops.reverse.foldLeft(Seq(Interval(l = 2026L, r = 2026L))) { (intervals, op) =>
      val previous = intervals.flatMap { interval =>
        op match {
          case s"acc + $x if acc < $y" =>
            val applied = interval.shiftBy(-x.toLong).intersect(atMost(y.toLong - 1))
            val skipped = interval.intersect(atLeast(y.toLong))
            Seq(applied, skipped).flatten
          case s"acc + $x if acc > $y" =>
            val applied = interval.shiftBy(-x.toLong).intersect(atLeast(y.toLong + 1))
            val skipped = interval.intersect(atMost(y.toLong))
            Seq(applied, skipped).flatten
          case s"acc + $x" => Seq(interval.shiftBy(-x.toLong))
          case s"$x - acc if acc < $y" =>
            val applied = interval.reflect(x.toLong).intersect(atMost(y.toLong - 1))
            val skipped = interval.intersect(atLeast(y.toLong))
            Seq(applied, skipped).flatten
          case s"$x - acc if acc > $y" =>
            val applied = interval.reflect(x.toLong).intersect(atLeast(y.toLong + 1))
            val skipped = interval.intersect(atMost(y.toLong))
            Seq(applied, skipped).flatten
          case s"$x - acc" => Seq(interval.reflect(x.toLong))
        }
      }
      mergeIntervals(previous)
    }
    intervals.map(range => range.r - range.l + 1).sum
  }

  private def mergeIntervals(intervals: Seq[Interval]): Seq[Interval] =
    intervals.sortBy(_.l).foldLeft(List.empty[Interval]) {
      case (curr :: tail, next) if next.l <= curr.r || next.l == curr.r + 1 =>
        Interval(curr.l, curr.r.max(next.r)) :: tail
      case (intervals, next) => next :: intervals
    }.reverse

}
