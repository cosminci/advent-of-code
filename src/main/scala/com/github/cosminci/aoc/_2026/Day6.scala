package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings

import scala.annotation.tailrec

object Day6 {

  def main(args: Array[String]): Unit = {
    val graph = parseInput(loadInputAsStrings("2026/day6.txt"))

    println(s"Part 1: ${findLightInTheMiddle(graph)}")
    println(s"Part 2: ${find2026Coordinates(graph).mkString}")
  }

  final case class Pos(x: Int, y: Int) {
    def +(other: Pos): Pos = Pos(x + other.x, y + other.y)
    def -(other: Pos): Pos = Pos(x - other.x, y - other.y)
  }
  case class Orientation(swapAxes: Boolean, signX: Int, signY: Int) {
    def transform(p: Pos): Pos = if (swapAxes) Pos(signX * p.y, signY * p.x) else Pos(signX * p.x, signY * p.y)
  }

  private def findLightInTheMiddle(graph: Map[Int, Set[Int]]): Int = {
    val corners = graph.keySet.filter(graph(_).size == 2)
    @tailrec
    def bfs(toVisit: Seq[Set[Int]], visited: Seq[Set[Int]]): Int = {
      val (nextToVisit, nextVisited) = toVisit.zip(visited).map { case (frontier, visited) =>
        val nextFrontier = frontier.flatMap(graph).diff(visited)
        (nextFrontier, visited ++ nextFrontier)
      }.unzip
      nextToVisit.reduce(_ intersect _).toSeq match {
        case Seq(center) => center
        case _           => bfs(nextToVisit, nextVisited)
      }
    }
    bfs(toVisit = Seq(corners), visited = Seq(corners))
  }

  private def find2026Coordinates(graph: Map[Int, Set[Int]]): Option[Pos] = {
    val grid                                 = placeGrid(graph)
    val (pos1Target, pos2Target, pos3Target) = (Pos(47, 30), Pos(29, 59), Pos(56, 35))

    val orientations = for {
      swap  <- Seq(false, true)
      signX <- Seq(1, -1)
      signY <- Seq(1, -1)
    } yield Orientation(swap, signX, signY)

    orientations.find { orientation =>
      orientation.transform(grid(2) - grid(1)) == (pos2Target - pos1Target) &&
      orientation.transform(grid(3) - grid(1)) == (pos3Target - pos1Target)
    }.map(orientation => pos1Target + orientation.transform(grid(2026) - grid(1)))
  }

  private def placeGrid(graph: Map[Int, Set[Int]]) = {
    def calculateDistances(start: Int) = {
      @tailrec
      def bfs(toVisit: Set[Int], distance: Int, visited: Map[Int, Int]): Map[Int, Int] =
        if (toVisit.isEmpty) visited
        else {
          val next = toVisit.flatMap(graph).filterNot(visited.contains)
          bfs(next, distance + 1, visited ++ next.map(_ -> (distance + 1)))
        }

      bfs(toVisit = Set(start), distance = 0, visited = Map(start -> 0))
    }

    val corners        = graph.keySet.filter(graph(_).size == 2)
    val cornerA        = corners.head
    val distancesFromA = calculateDistances(cornerA)
    val cornerB        = (corners - cornerA).minBy(distancesFromA)
    val distancesFromB = calculateDistances(cornerB)

    graph.keySet.map { id =>
      val y = (distancesFromA(id) - distancesFromB(id) + distancesFromA(cornerB)) / 2
      id -> Pos(distancesFromA(id) - y, y)
    }.toMap
  }

  private def parseInput(input: Seq[String]) =
    input.foldLeft(Map.empty[Int, Set[Int]].withDefaultValue(Set.empty)) { case (graph, line) =>
      val Array(current, neighbours) = line.split('-')
      val (curr, nei)                = (current.toInt, neighbours.split(',').map(_.trim.toInt).toSet)
      nei.foldLeft(graph.updated(curr, graph(curr) ++ nei))((graph, n) => graph.updated(n, graph(n) + curr))
    }

}
