package com.github.cosminci.aoc._2026

import com.github.cosminci.aoc.utils.loadInputAsStrings

import scala.annotation.tailrec
import scala.collection.immutable.TreeMap

object Day10 {

  def main(args: Array[String]): Unit = {
    val input = parseInput(loadInputAsStrings("2026/day10.txt"))

    println(s"Part 1: ${input.map { case (robots, region) => findShortestPathsIndependently(robots, region) }.product}")
    println(s"Part 2: ${input.map { case (robots, region) => findShortestPathsSynchronized(robots, region) }.product}")
  }

  final case class Region(crystals: Set[Pos], shelters: Set[Pos])
  object Region { def empty = Region(Set.empty, Set.empty) }
  final case class Pos(r: Int, c: Int) {
    def +(other: Pos) = Pos(r + other.r, c + other.c)
  }

  private def findShortestPathsIndependently(robots: Set[Pos], region: Region): Long = {
    val distanceToShelter = computeBfsDistances(region.shelters, region)
    robots.iterator.map(robot => distanceToShelter(robot).toLong).sum
  }

  type Priority  = Int // max steps to shelter of all robots + steps so far
  type UniqueId  = Int // unique id to model the priority queue as a TreeMap
  type PQueueKey = (Priority, UniqueId)
  private def findShortestPathsSynchronized(robots: Set[Pos], region: Region): Long = {
    val distanceToShelter = computeBfsDistances(region.shelters, region)
    @tailrec
    def loop(toVisit: TreeMap[PQueueKey, (Set[Pos], Int)], visited: Map[Set[Pos], Int], id: Int): Long = {
      val (_, (curr, steps)) = toVisit.head
      if (visited(curr) < steps) loop(toVisit.tail, visited, id)
      else if (curr.subsetOf(region.shelters)) steps
      else {
        val candidates = directions.map(dir => curr.map(move(_, dir, region))).toSet
        val (nextToVisit, nextVisited, nextId) = candidates.foldLeft(toVisit.tail, visited, id) {
          case ((toVisit, visited, id), next) =>
            if (visited.get(next).exists(_ <= steps + 1)) (toVisit, visited, id)
            else {
              val heuristic   = next.map(distanceToShelter).max
              val nextToVisit = toVisit + ((steps + 1 + heuristic, id) -> (next, steps + 1))
              (nextToVisit, visited.updated(next, steps + 1), id + 1)
            }
        }
        loop(nextToVisit, nextVisited, nextId)
      }
    }
    val initialToVisit = TreeMap((robots.map(distanceToShelter).max, 0) -> (robots, 0))
    loop(toVisit = initialToVisit, visited = Map(robots -> 0), id = 1)
  }

  private def computeBfsDistances(start: Set[Pos], region: Region): Map[Pos, Int] = {
    @tailrec
    def loop(toVisit: Set[Pos], visited: Map[Pos, Int], steps: Int): Map[Pos, Int] = {
      if (toVisit.isEmpty) visited
      else {
        val next = toVisit.flatMap(curr => directions.map(move(curr, _, region))).diff(visited.keySet)
        loop(next, visited ++ next.map(_ -> (steps + 1)), steps + 1)
      }
    }
    loop(toVisit = start, visited = start.map(_ -> 0).toMap, steps = 0)
  }

  private val directions = Seq(Pos(-1, 0), Pos(1, 0), Pos(0, -1), Pos(0, 1))
  private def move(pos: Pos, dir: Pos, region: Region) =
    if (region.crystals.contains(pos + dir)) pos else pos + dir

  private def parseInput(lines: Seq[String]) = {
    def parseRegion(lines: Seq[String]) =
      (for (r <- lines.indices; c <- lines(r).indices) yield { (r, c) })
        .foldLeft((Set.empty[Pos], Region.empty)) { case ((robots, region), (r, c)) =>
          lines(r)(c) match {
            case '#' => (robots, region.copy(crystals = region.crystals + Pos(r, c)))
            case 'S' => (robots, region.copy(shelters = region.shelters + Pos(r, c)))
            case '@' => (robots + Pos(r, c), region)
            case '.' => (robots, region)
          }
        }
    lines.mkString("\n").split("\n\n").toSeq.map(_.split("\n").toSeq).map(parseRegion)
  }

}
