package aoc

import scala.io.Source

object Day03 extends App:
  val example = """987654321111111
    |811111111111119
    |234234234234278
    |818181911112111""".stripMargin

  def maxJoltage(bank: String): Int =
    val digits = bank.map(_.asDigit)
    var maxVal = 0
    
    for i <- 0 until digits.length do
      for j <- i + 1 until digits.length do
        val value = digits(i) * 10 + digits(j)
        if value > maxVal then maxVal = value
    
    maxVal

  def solvePart1(input: String): Int =
    input.trim.linesIterator
      .filter(_.nonEmpty)
      .map(maxJoltage)
      .sum

  def solvePart2(input: String): Long =
    // Select exactly 12 batteries (positions) to maximize the 12-digit number formed
    def maxJoltage12(bank: String): Long =
      val n = bank.length
      if n < 12 then return 0L
      
      // Greedy approach: for each position in the result (0 to 11),
      // pick the largest digit we can that still leaves enough digits for remaining positions
      val result = new StringBuilder
      var startIdx = 0
      
      for pos <- 0 until 12 do
        val remainingPositions = 11 - pos
        val endIdx = n - remainingPositions  // exclusive
        
        // Find the largest digit in range [startIdx, endIdx)
        var maxDigit = '0'
        var maxDigitIdx = startIdx
        for i <- startIdx until endIdx do
          if bank(i) > maxDigit then
            maxDigit = bank(i)
            maxDigitIdx = i
        
        result.append(maxDigit)
        startIdx = maxDigitIdx + 1
      
      result.toString.toLong
    
    input.trim.linesIterator
      .filter(_.nonEmpty)
      .map(maxJoltage12)
      .sum

  val input =
    val resourcePath = Option(getClass.getResource("/day03.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day03.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day03.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  println(s"Day 03 Part 1: ${solvePart1(input)}")
  println(s"Day 03 Part 2: ${solvePart2(input)}")
