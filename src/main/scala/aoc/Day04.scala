package aoc

import scala.io.Source

object Day04 extends App:
  val example = """..@@.@@@@.
    |@@@.@.@.@@
    |@@@@@.@.@@
    |@.@@@@..@.
    |@@.@@@@.@@
    |.@@@@@@@.@
    |.@.@.@.@@@
    |@.@@@.@@@@
    |.@@@@@@@@.
    |@.@.@@@.@.""".stripMargin

  def solvePart1(input: String): Int =
    val grid = input.trim.linesIterator.toArray
    val rows = grid.length
    val cols = grid(0).length
    
    val directions = List(
      (-1, -1), (-1, 0), (-1, 1),
      (0, -1),          (0, 1),
      (1, -1), (1, 0), (1, 1)
    )
    
    def countAdjacentRolls(row: Int, col: Int): Int =
      directions.count { case (dr, dc) =>
        val nr = row + dr
        val nc = col + dc
        nr >= 0 && nr < rows && nc >= 0 && nc < cols && grid(nr)(nc) == '@'
      }
    
    var count = 0
    for row <- 0 until rows do
      for col <- 0 until cols do
        if grid(row)(col) == '@' && countAdjacentRolls(row, col) < 4 then
          count += 1
    
    count

  def solvePart2(input: String): Int =
    // Iteratively remove accessible rolls until none are accessible
    val grid = input.trim.linesIterator.map(_.toArray).toArray
    val rows = grid.length
    val cols = grid(0).length
    
    val directions = List(
      (-1, -1), (-1, 0), (-1, 1),
      (0, -1),          (0, 1),
      (1, -1), (1, 0), (1, 1)
    )
    
    def countAdjacentRolls(row: Int, col: Int): Int =
      directions.count { case (dr, dc) =>
        val nr = row + dr
        val nc = col + dc
        nr >= 0 && nr < rows && nc >= 0 && nc < cols && grid(nr)(nc) == '@'
      }
    
    def isAccessible(row: Int, col: Int): Boolean =
      grid(row)(col) == '@' && countAdjacentRolls(row, col) < 4
    
    var totalRemoved = 0
    var changed = true
    
    while changed do
      changed = false
      // Find all currently accessible rolls
      val toRemove = for
        row <- 0 until rows
        col <- 0 until cols
        if isAccessible(row, col)
      yield (row, col)
      
      if toRemove.nonEmpty then
        changed = true
        totalRemoved += toRemove.length
        for (row, col) <- toRemove do
          grid(row)(col) = '.'
    
    totalRemoved

  val input =
    val resourcePath = Option(getClass.getResource("/day04.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day04.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day04.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  println(s"Day 04 Part 1: ${solvePart1(input)}")
  println(s"Day 04 Part 2: ${solvePart2(input)}")
