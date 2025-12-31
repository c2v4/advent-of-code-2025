package aoc

import scala.io.Source

object Day07 extends App:
  val example = """.......S.......
    |...............
    |.......^.......
    |...............
    |......^.^......
    |...............
    |.....^.^.^.....
    |...............
    |....^.^...^....
    |...............
    |...^.^...^.^...
    |...............
    |..^...^.....^..
    |...............
    |.^.^.^.^.^...^.
    |...............""".stripMargin

  def solvePart1(input: String): Int =
    val grid = input.linesIterator.toArray
    val rows = grid.length
    val cols = grid(0).length
    
    val sRow = grid.indexWhere(_.contains('S'))
    val sCol = grid(sRow).indexOf('S')
    
    var splitCount = 0
    var activeBeams = Set((sRow, sCol))
    
    for row <- sRow + 1 until rows do
      val nextBeams = scala.collection.mutable.Set[(Int, Int)]()
      
      for (_, col) <- activeBeams do
        val cell = grid(row)(col)
        cell match
          case '^' =>
            splitCount += 1
            if col - 1 >= 0 then nextBeams += ((row, col - 1))
            if col + 1 < cols then nextBeams += ((row, col + 1))
          case _ =>
            nextBeams += ((row, col))
      
      activeBeams = nextBeams.toSet
    
    splitCount

  def solvePart2(input: String): Long =
    // Count total number of timelines (each splitter doubles the timeline count for that beam)
    val grid = input.linesIterator.toArray
    val rows = grid.length
    val cols = grid(0).length
    
    val sRow = grid.indexWhere(_.contains('S'))
    val sCol = grid(sRow).indexOf('S')
    
    // Track (column -> number of timelines at that position)
    var activeBeams = Map(sCol -> 1L)
    
    for row <- sRow + 1 until rows do
      val nextBeams = scala.collection.mutable.Map[Int, Long]().withDefaultValue(0L)
      
      for (col, count) <- activeBeams do
        val cell = grid(row)(col)
        cell match
          case '^' =>
            // Each timeline splits into two
            if col - 1 >= 0 then nextBeams(col - 1) += count
            if col + 1 < cols then nextBeams(col + 1) += count
          case _ =>
            nextBeams(col) += count
      
      activeBeams = nextBeams.toMap
    
    activeBeams.values.sum

  val input =
    val resourcePath = Option(getClass.getResource("/day07.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day07.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day07.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  println(s"Day 07 Part 1: ${solvePart1(input)}")
  println(s"Day 07 Part 2: ${solvePart2(input)}")
