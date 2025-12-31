package aoc

import scala.io.Source

object Day05 extends App:
  val example = """3-5
    |10-14
    |16-20
    |12-18
    |
    |1
    |5
    |8
    |11
    |17
    |32""".stripMargin

  def solvePart1(input: String): Int =
    val parts = input.split("\n\n")
    
    val ranges = parts(0).trim.linesIterator.map { line =>
      val Array(start, end) = line.split("-")
      (start.toLong, end.toLong)
    }.toList
    
    val ingredients = parts(1).trim.linesIterator.map(_.toLong).toList
    
    def isFresh(id: Long): Boolean =
      ranges.exists { case (start, end) => id >= start && id <= end }
    
    ingredients.count(isFresh)

  def solvePart2(input: String): Long =
    // Count unique IDs covered by all ranges (union of ranges)
    val parts = input.split("\n\n")
    
    val ranges = parts(0).trim.linesIterator.map { line =>
      val Array(start, end) = line.split("-")
      (start.toLong, end.toLong)
    }.toList.sortBy(_._1)
    
    // Merge overlapping ranges and count total unique IDs
    var mergedRanges = List.empty[(Long, Long)]
    for (start, end) <- ranges do
      if mergedRanges.isEmpty then
        mergedRanges = List((start, end))
      else
        val (lastStart, lastEnd) = mergedRanges.last
        if start <= lastEnd + 1 then
          // Overlapping or adjacent, merge
          mergedRanges = mergedRanges.init :+ (lastStart, math.max(lastEnd, end))
        else
          mergedRanges = mergedRanges :+ (start, end)
    
    mergedRanges.map { case (s, e) => e - s + 1 }.sum

  val input =
    val resourcePath = Option(getClass.getResource("/day05.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day05.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day05.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  println(s"Day 05 Part 1: ${solvePart1(input)}")
  println(s"Day 05 Part 2: ${solvePart2(input)}")
