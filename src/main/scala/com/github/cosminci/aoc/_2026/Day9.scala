package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings

import scala.annotation.tailrec

object Day9 {

  def main(args: Array[String]): Unit = {
    val (known, unknown) = parseBoard(loadInputAsStrings("2026/day9.txt"))

    println(s"Part 1: ${calculatePrintingTime(fillBoard(known, unknown, requiresSingleLoop = false))}")
    println(s"Part 2: ${calculatePrintingTime(fillBoard(known, unknown, requiresSingleLoop = true))}")
  }

  final case class Pos(r: Int, c: Int) {
    def +(other: Pos) = Pos(r + other.r, c + other.c)
    def -(other: Pos) = Pos(r - other.r, c - other.c)
  }

  private val printDuration = Map('|' -> 2, '-' -> 3, 'F' -> 5, '7' -> 7, 'L' -> 11, 'J' -> 13, '#' -> 0)
  private val directions    = Seq(Pos(-1, 0), Pos(1, 0), Pos(0, -1), Pos(0, 1))
  private val shapeDirections = Map(
    'L' -> Seq(Pos(-1, 0), Pos(0, 1)),
    '7' -> Seq(Pos(1, 0), Pos(0, -1)),
    'F' -> Seq(Pos(1, 0), Pos(0, 1)),
    'J' -> Seq(Pos(-1, 0), Pos(0, -1)),
    '-' -> Seq(Pos(0, -1), Pos(0, 1)),
    '|' -> Seq(Pos(-1, 0), Pos(1, 0))
  )

  private def calculatePrintingTime(known: Map[Pos, Char]) =
    known.toSeq.map { case (pos, ch) => printDuration(ch) * (1 + pos.r + pos.c * 1000L) }.sum

  private def fillBoard(known: Map[Pos, Char], unknown: Set[Pos], requiresSingleLoop: Boolean) = {
    val nonWallCount = unknown.size + known.values.count(_ != '#')

    @tailrec
    def loop(known: Map[Pos, Char], unknown: Set[Pos]): Map[Pos, Char] = {
      val newKnown = unknown.flatMap { pos =>
        val blockedDir = if (requiresSingleLoop) findBlockedDir(pos, known, nonWallCount) else None
        findPossibleShapes(pos, known, unknown)
          .filter(ch => blockedDir.forall(d => !shapeDirections(ch).contains(d))) match {
          case Seq(ch) => Some(pos -> ch)
          case _       => None
        }
      }.toMap
      if (newKnown.isEmpty) known
      else loop(known ++ newKnown, unknown -- newKnown.keySet)
    }

    loop(known, unknown)
  }

  private def findBlockedDir(pos: Pos, known: Map[Pos, Char], nonWallCount: Int) = {
    def dirsFrom(p: Pos) = known.get(p).flatMap(shapeDirections.get).getOrElse(Seq.empty)

    @tailrec
    def walkPath(previous: Pos, current: Pos, pathSize: Int): (Pos, Int) =
      known.get(current).flatMap(shapeDirections.get) match {
        case None => (current, pathSize)
        case Some(Seq(dirA, dirB)) =>
          val dir = if (current + dirA != previous) dirA else dirB
          walkPath(current, current + dir, pathSize + 1)
      }

    directions.filter(to => dirsFrom(pos + to).exists(from => pos + to + from == pos)) match {
      case Seq(dir) =>
        val (end, pathSize) = walkPath(previous = pos, current = pos + dir, pathSize = 2)
        if (pathSize == nonWallCount || known.contains(end)) None
        else directions.find(d => pos + d == end)
      case _ => None
    }
  }

  private def findPossibleShapes(pos: Pos, known: Map[Pos, Char], unknown: Set[Pos]) = {
    val (requiredDirs, forbiddenDirs) =
      directions.foldLeft((Set.empty[Pos], Set.empty[Pos])) { case ((requiredDirs, forbiddenDirs), dir) =>
        if (!unknown.contains(pos + dir) && !known.contains(pos + dir)) (requiredDirs, forbiddenDirs + dir)
        else
          known.get(pos + dir) match {
            case None | Some('.') => (requiredDirs, forbiddenDirs)
            case Some('#')        => (requiredDirs, forbiddenDirs + dir)
            case Some(neiCh) =>
              if (shapeDirections(neiCh).contains(Pos(-dir.r, -dir.c))) (requiredDirs + dir, forbiddenDirs)
              else (requiredDirs, forbiddenDirs + dir)
          }
      }

    shapeDirections.collect {
      case (ch, dirs) if requiredDirs.forall(dirs.contains) && !dirs.exists(forbiddenDirs.contains) => ch
    }
  }

  private def parseBoard(board: Seq[String]) = {
    val positions           = for (r <- board.indices; c <- board(r).indices) yield Pos(r, c)
    val (unknown, knownPos) = positions.toSet.partition(pos => board(pos.r)(pos.c) == '.')
    (knownPos.map(pos => pos -> board(pos.r)(pos.c)).toMap, unknown)
  }

}
