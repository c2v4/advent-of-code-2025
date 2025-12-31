package aoc

import scala.io.Source

object Day06 extends App:
  val example = """123 328  51 64 
    | 45 64  387 23 
    |  6 98  215 314
    |*   +   *   +  """.stripMargin

  def solvePart1(input: String): BigInt =
    val lines = input.linesIterator.toArray
    
    val maxLen = lines.map(_.length).max
    val paddedLines = lines.map(_.padTo(maxLen, ' '))
    
    val separatorCols = (0 until maxLen).filter { col =>
      paddedLines.forall(line => col >= line.length || line(col) == ' ')
    }.toSet
    
    val problems = scala.collection.mutable.ListBuffer[List[Int]]()
    var currentProblem = scala.collection.mutable.ListBuffer[Int]()
    
    for col <- 0 until maxLen do
      if separatorCols.contains(col) then
        if currentProblem.nonEmpty then
          problems += currentProblem.toList
          currentProblem = scala.collection.mutable.ListBuffer[Int]()
      else
        currentProblem += col
    
    if currentProblem.nonEmpty then
      problems += currentProblem.toList
    
    var grandTotal = BigInt(0)
    
    for problemCols <- problems.toList do
      val lastLine = paddedLines.last
      val operator = problemCols.map(lastLine(_)).mkString.trim.head
      
      val numbers = scala.collection.mutable.ListBuffer[BigInt]()
      for row <- 0 until paddedLines.length - 1 do
        val numStr = problemCols.map(paddedLines(row)(_)).mkString.trim
        if numStr.nonEmpty then
          numbers += BigInt(numStr)
      
      val result = operator match
        case '+' => numbers.sum
        case '*' => numbers.product
      
      grandTotal += result
    
    grandTotal

  def solvePart2(input: String): BigInt =
    // Read right-to-left, each column is a number (most significant digit at top)
    val lines = input.linesIterator.toArray
    
    val maxLen = lines.map(_.length).max
    val paddedLines = lines.map(_.padTo(maxLen, ' '))
    
    // Find separator columns (all spaces)
    val separatorCols = (0 until maxLen).filter { col =>
      paddedLines.forall(line => col >= line.length || line(col) == ' ')
    }.toSet
    
    // Group columns into problems
    val problems = scala.collection.mutable.ListBuffer[List[Int]]()
    var currentProblem = scala.collection.mutable.ListBuffer[Int]()
    
    for col <- 0 until maxLen do
      if separatorCols.contains(col) then
        if currentProblem.nonEmpty then
          problems += currentProblem.toList
          currentProblem = scala.collection.mutable.ListBuffer[Int]()
      else
        currentProblem += col
    
    if currentProblem.nonEmpty then
      problems += currentProblem.toList
    
    var grandTotal = BigInt(0)
    
    // Process problems right-to-left
    for problemCols <- problems.toList.reverse do
      val lastLine = paddedLines.last
      val operator = problemCols.map(lastLine(_)).mkString.trim.head
      
      // Each column becomes a number (read top-to-bottom)
      val numbers = scala.collection.mutable.ListBuffer[BigInt]()
      for col <- problemCols do
        val numStr = (0 until paddedLines.length - 1)
          .map(row => paddedLines(row)(col))
          .mkString
          .trim
        if numStr.nonEmpty && numStr.forall(_.isDigit) then
          numbers += BigInt(numStr)
      
      val result = operator match
        case '+' => numbers.sum
        case '*' => numbers.product
      
      grandTotal += result
    
    grandTotal

  val input =
    val resourcePath = Option(getClass.getResource("/day06.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day06.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day06.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  println(s"Day 06 Part 1: ${solvePart1(input)}")
  println(s"Day 06 Part 2: ${solvePart2(input)}")
