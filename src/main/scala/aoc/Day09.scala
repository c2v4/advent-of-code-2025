package aoc

import scala.io.Source

object Day09 extends App:
  val example = """7,1
    |11,1
    |11,7
    |9,7
    |9,5
    |2,5
    |2,3
    |7,3""".stripMargin

  def solvePart1(input: String): Long =
    val tiles = input.trim.linesIterator.map { line =>
      val Array(x, y) = line.split(",").map(_.toLong)
      (x, y)
    }.toList
    
    var maxArea = 0L
    
    for i <- tiles.indices do
      for j <- i + 1 until tiles.length do
        val (x1, y1) = tiles(i)
        val (x2, y2) = tiles(j)
        
        val width = math.abs(x2 - x1) + 1
        val height = math.abs(y2 - y1) + 1
        val area = width * height
        
        if area > maxArea then
          maxArea = area
    
    maxArea

  def solvePart2(input: String): Long =
    // Red tiles form a closed loop. The polygon edges and interior are "green".
    // Find the largest rectangle with red corners where all cells are red or green.
    // Use coordinate compression since coordinates can be huge.
    
    val redTiles = input.trim.linesIterator.map { line =>
      val Array(x, y) = line.split(",").map(_.toInt)
      (x, y)
    }.toList
    
    val redSet = redTiles.toSet
    
    // Build edge segments (not individual points)
    case class HSegment(y: Int, x1: Int, x2: Int)  // x1 <= x2
    case class VSegment(x: Int, y1: Int, y2: Int)  // y1 <= y2
    
    val hSegments = scala.collection.mutable.ListBuffer[HSegment]()
    val vSegments = scala.collection.mutable.ListBuffer[VSegment]()
    
    for i <- redTiles.indices do
      val (x1, y1) = redTiles(i)
      val (x2, y2) = redTiles((i + 1) % redTiles.length)
      
      if y1 == y2 then
        hSegments += HSegment(y1, math.min(x1, x2), math.max(x1, x2))
      else
        vSegments += VSegment(x1, math.min(y1, y2), math.max(y1, y2))
    
    // Check if a point is on the polygon boundary
    def isOnEdge(x: Int, y: Int): Boolean =
      hSegments.exists(s => s.y == y && x >= s.x1 && x <= s.x2) ||
      vSegments.exists(s => s.x == x && y >= s.y1 && y <= s.y2)
    
    // Check if a point is inside using ray casting (count crossings to the right)
    def isInside(x: Int, y: Int): Boolean =
      if isOnEdge(x, y) then return true
      
      // Count vertical segments that cross the horizontal ray from (x, y) going right
      var crossings = 0
      for seg <- vSegments do
        if seg.x > x && y > seg.y1 && y < seg.y2 then
          crossings += 1
      
      crossings % 2 == 1
    
    // Check if an entire rectangle is valid (all points inside or on edge)
    def isRectValid(x1: Int, y1: Int, x2: Int, y2: Int): Boolean =
      val minX = math.min(x1, x2)
      val maxX = math.max(x1, x2)
      val minY = math.min(y1, y2)
      val maxY = math.max(y1, y2)
      
      // Check corners
      if !isInside(minX, minY) || !isInside(maxX, minY) ||
         !isInside(minX, maxY) || !isInside(maxX, maxY) then
        return false
      
      // Check edges - for each segment that crosses our rectangle boundary, 
      // we need to ensure no "outside" points leak in
      
      // The rectangle is valid if and only if there's no vertical segment 
      // that enters from the side and splits the rectangle
      for seg <- vSegments do
        if seg.x > minX && seg.x < maxX then
          // This vertical segment could cut through our rectangle
          if seg.y1 <= minY && seg.y2 >= maxY then
            return false  // Complete vertical cut
          if seg.y1 > minY && seg.y1 < maxY then
            return false  // Partial cut from below
          if seg.y2 > minY && seg.y2 < maxY then
            return false  // Partial cut from above
      
      for seg <- hSegments do
        if seg.y > minY && seg.y < maxY then
          if seg.x1 <= minX && seg.x2 >= maxX then
            return false  // Complete horizontal cut
          if seg.x1 > minX && seg.x1 < maxX then
            return false  // Partial cut from left
          if seg.x2 > minX && seg.x2 < maxX then
            return false  // Partial cut from right
      
      true
    
    // Try all pairs of red tiles as rectangle corners
    var maxArea = 0L
    
    for i <- redTiles.indices do
      for j <- i + 1 until redTiles.length do
        val (x1, y1) = redTiles(i)
        val (x2, y2) = redTiles(j)
        
        val width = math.abs(x2 - x1) + 1
        val height = math.abs(y2 - y1) + 1
        val area = width.toLong * height.toLong
        
        if area > maxArea && isRectValid(x1, y1, x2, y2) then
          maxArea = area
    
    maxArea

  val input =
    val resourcePath = Option(getClass.getResource("/day09.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day09.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day09.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  println(s"Day 09 Part 1: ${solvePart1(input)}")
  println(s"Day 09 Part 2: ${solvePart2(input)}")
