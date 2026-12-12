package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings
import scala.annotation.tailrec
import scala.collection.mutable

object Day12 {

  def main(args: Array[String]): Unit = {
    val rooms = parseInput(loadInputAsStrings("2026/day12.txt"))
    println(s"Part 1: ${findMinStepsToTraverseRooms(rooms)}")
  }

  private type GridPos = Pos
  private type Side    = Pos
  final case class SearchState(roomPosInGrid: GridPos, sideInRoom: Side)
  final case class Pos(r: Int, c: Int) {
    def +(side: Side): GridPos = Pos(r + side.r, c + side.c)
  }

  private def findMinStepsToTraverseRooms(rooms: Map[Char, (Seq[String], Seq[String])]): Long = {
    val mundaneDistances = rooms.map { case (name, (_, room)) => name -> findMundaneDistances(room) }
    val recursiveDistances = (0 to 8).foldLeft(mundaneDistances) { (prev, _) =>
      rooms.map { case (name, (layout, _)) => name -> findRecursiveDistances(layout, prev) }
    }
    recursiveDistances('T')(Pos(0, -1))(Pos(0, 1))
  }

  private def findMundaneDistances(room: Seq[String]): Map[Side, Map[Side, Long]] = {
    @tailrec
    def loop(toVisit: Set[GridPos], visited: Map[GridPos, Long], steps: Long): Map[GridPos, Long] =
      if (toVisit.isEmpty) visited
      else {
        val nextToVisit = toVisit.flatMap(findFloorNeighbours(_, room)).filterNot(visited.contains)
        loop(nextToVisit, visited ++ nextToVisit.iterator.map(_ -> (steps + 1)), steps + 1)
      }
    val sideToOpening = buildSideToOpening(room.length)
    sideToOpening.map { case (entry, start) =>
      val distances = loop(Set(start), Map(start -> 0L), 0L)
      entry -> (sideToOpening - entry).flatMap { case (exit, end) => distances.get(end).map(exit -> _) }
    }
  }

  private def findRecursiveDistances(layout: Seq[String], prev: Map[Char, Map[Side, Map[Side, Long]]]) = {
    def distancesFrom(start: SearchState): Map[SearchState, Long] = {
      val toVisit = mutable.PriorityQueue.empty[(SearchState, Long)](Ordering.by { case (_, steps) => -steps })
      @tailrec
      def loop(visited: Map[SearchState, Long]): Map[SearchState, Long] =
        if (toVisit.isEmpty) visited
        else {
          val (state, steps) = toVisit.dequeue()
          if (visited.contains(state)) loop(visited)
          else {
            findMoves(state, layout, prev).foreach { case (next, cost) =>
              if (!visited.contains(next)) toVisit.enqueue(next -> (steps + cost))
            }
            loop(visited.updated(state, steps))
          }
        }
      toVisit.enqueue(start -> 0L)
      loop(visited = Map.empty)
    }

    val sideToOpening = buildSideToOpening(layout.length).map { case (side, pos) => side -> SearchState(pos, side) }
    sideToOpening.map { case (entry, start) =>
      val distances = distancesFrom(start)
      entry -> (sideToOpening - entry).flatMap { case (exit, end) => distances.get(end).map(exit -> _) }
    }
  }

  private def findMoves(state: SearchState, room: Seq[String], distances: Map[Char, Map[Side, Map[Side, Long]]]) = {
    val SearchState(pos, side) = state
    val within = distances(room(pos.r)(pos.c))(side).iterator.map {
      case (exit, cost) => SearchState(pos, exit) -> cost
    }.toVector

    val (adjacentRoom, oppositeSide) = (pos + side, Pos(-side.r, -side.c))
    within ++ Option.when(isWithinBounds(adjacentRoom, room))(SearchState(adjacentRoom, oppositeSide) -> 1L)
  }

  private def buildSideToOpening(n: Int): Map[Side, GridPos] = Map(
    Pos(-1, 0) -> Pos(0, n / 2),
    Pos(1, 0)  -> Pos(n - 1, n / 2),
    Pos(0, -1) -> Pos(n / 2, 0),
    Pos(0, 1)  -> Pos(n / 2, n - 1)
  )

  private def findFloorNeighbours(pos: GridPos, room: Seq[String]) =
    Seq(Pos(-1, 0), Pos(1, 0), Pos(0, -1), Pos(0, 1))
      .map(dir => pos + dir).filter(p => isWithinBounds(p, room) && room(p.r)(p.c) == '.')

  private def isWithinBounds(pos: GridPos, room: Seq[String]) =
    pos.r.min(pos.c) >= 0 && pos.r.max(pos.c) < room.length

  private def parseInput(lines: Seq[String]) =
    lines.mkString("\n").trim.split("\n\\s*\n(?=Room )").map { block =>
      val Array(header, recursiveMode, mundaneMode) = block.split("\n\\s*\n")
      header.charAt(6) -> (recursiveMode.linesIterator.toSeq, mundaneMode.linesIterator.toSeq)
    }.toMap

}
