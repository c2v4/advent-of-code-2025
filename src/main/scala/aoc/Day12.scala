package aoc

import scala.io.Source
import scala.collection.mutable
import scala.util.boundary
import scala.util.boundary.break

object Day12 extends App:
  val example = """0:
    |###
    |##.
    |##.
    |
    |1:
    |###
    |##.
    |.##
    |
    |2:
    |.##
    |###
    |##.
    |
    |3:
    |##.
    |###
    |##.
    |
    |4:
    |###
    |#..
    |###
    |
    |5:
    |###
    |.#.
    |###
    |
    |4x4: 0 0 0 0 2 0
    |12x5: 1 0 1 0 2 2
    |12x5: 1 0 1 0 3 2""".stripMargin

  type Shape = Set[(Int, Int)]
  
  def parseShape(lines: List[String]): Shape =
    val cells = for
      (line, row) <- lines.zipWithIndex
      (char, col) <- line.zipWithIndex
      if char == '#'
    yield (row, col)
    cells.toSet
  
  def normalize(shape: Shape): Shape =
    if shape.isEmpty then shape
    else
      val minRow = shape.map(_._1).min
      val minCol = shape.map(_._2).min
      shape.map { case (r, c) => (r - minRow, c - minCol) }
  
  def rotate90(shape: Shape): Shape =
    normalize(shape.map { case (r, c) => (c, -r) })
  
  def flipH(shape: Shape): Shape =
    normalize(shape.map { case (r, c) => (r, -c) })
  
  def allOrientations(shape: Shape): Set[Shape] =
    val rotations = List(shape, rotate90(shape), rotate90(rotate90(shape)), rotate90(rotate90(rotate90(shape))))
    val flipped = rotations.map(flipH)
    (rotations ++ flipped).map(normalize).toSet
  
  def canPlace(grid: Array[Array[Boolean]], shape: Shape, startRow: Int, startCol: Int, height: Int, width: Int): Boolean =
    shape.forall { case (dr, dc) =>
      val r = startRow + dr
      val c = startCol + dc
      r >= 0 && r < height && c >= 0 && c < width && !grid(r)(c)
    }
  
  def place(grid: Array[Array[Boolean]], shape: Shape, startRow: Int, startCol: Int): Unit =
    shape.foreach { case (dr, dc) =>
      grid(startRow + dr)(startCol + dc) = true
    }
  
  def unplace(grid: Array[Array[Boolean]], shape: Shape, startRow: Int, startCol: Int): Unit =
    shape.foreach { case (dr, dc) =>
      grid(startRow + dr)(startCol + dc) = false
    }
  
  def canFitAll(width: Int, height: Int, presentsList: List[Shape]): Boolean =
    if presentsList.isEmpty then return true
    
    val totalCells = width * height
    val neededCells = presentsList.map(_.size).sum
    
    // Quick check: we need at least as many cells as required by shapes
    if neededCells > totalCells then return false
    
    val grid = Array.fill(height, width)(false)
    
    def backtrack(presents: List[Shape]): Boolean =
      if presents.isEmpty then return true
      
      val present = presents.head
      val orientations = allOrientations(present)
      
      // Try to place this shape anywhere
      for
        orientation <- orientations
        startRow <- 0 until height
        startCol <- 0 until width
        if canPlace(grid, orientation, startRow, startCol, height, width)
      do
        place(grid, orientation, startRow, startCol)
        if backtrack(presents.tail) then return true
        unplace(grid, orientation, startRow, startCol)
      
      false
    
    // Sort by size descending for better pruning
    val sortedPresents = presentsList.sortBy(-_.size)
    backtrack(sortedPresents)

  def solvePart1(input: String): Int =
    val sections = input.split("\n\n")
    
    val shapes = mutable.Map[Int, Shape]()
    var i = 0
    while i < sections.length && sections(i).contains(":") && !sections(i).contains("x") do
      val lines = sections(i).split("\n").toList
      val idx = lines.head.stripSuffix(":").toInt
      val shapeLines = lines.tail
      shapes(idx) = parseShape(shapeLines)
      i += 1
    
    var fitCount = 0
    while i < sections.length do
      val regionSection = sections(i).split("\n")
      for line <- regionSection do
        val parts = line.split(": ")
        val sizePart = parts(0)
        val Array(widthStr, heightStr) = sizePart.split("x")
        val width = widthStr.toInt
        val height = heightStr.toInt
        
        val quantities = parts(1).split(" ").map(_.toInt)
        
        val presentsList = mutable.ListBuffer[Shape]()
        for (qty, shapeIdx) <- quantities.zipWithIndex do
          for _ <- 0 until qty do
            presentsList += shapes(shapeIdx)
        
        val sortedPresents = presentsList.sortBy(-_.size).toList
        
        if canFitAll(width, height, sortedPresents) then
          fitCount += 1
      
      i += 1
    
    fitCount

  def solvePart2(input: String): Int =
    // TODO: Implement Part 2 (bonus) when instructions are provided
    0

  val input =
    val resourcePath = Option(getClass.getResource("/day12.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day12.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day12.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  println(s"Day 12 Part 1: ${solvePart1(input)}")
  println(s"Day 12 Part 2: ${solvePart2(input)}")
