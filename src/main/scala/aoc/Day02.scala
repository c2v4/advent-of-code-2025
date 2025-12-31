package aoc

import scala.io.Source

object Day02 extends App:
  val example = "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,1698522-1698528,446443-446449,38593856-38593862,565653-565659,824824821-824824827,2121212118-2121212124"

  def findInvalidIdsInRange(start: BigInt, end: BigInt): List[BigInt] =
    val result = scala.collection.mutable.ListBuffer[BigInt]()
    val maxDigits = end.toString.length
    
    var patternLen = 1
    while patternLen <= (maxDigits + 1) / 2 do
      val minPattern = if patternLen == 1 then BigInt(1) else BigInt(10).pow(patternLen - 1)
      val maxPattern = BigInt(10).pow(patternLen) - 1
      val multiplier = BigInt(10).pow(patternLen) + 1
      
      val patternStart = (start / multiplier).max(minPattern)
      val adjustedStart = if patternStart * multiplier < start then patternStart + 1 else patternStart
      val patternEnd = (end / multiplier).min(maxPattern)
      
      if adjustedStart <= patternEnd && adjustedStart <= maxPattern then
        var p = adjustedStart
        while p <= patternEnd do
          val num = p * multiplier
          if num >= start && num <= end then
            result += num
          p += 1
      
      patternLen += 1
    
    result.toList

  def solvePart1(input: String): BigInt =
    val ranges = input.trim.split(",").map(_.trim).filter(_.nonEmpty)
    
    var sum = BigInt(0)
    for range <- ranges do
      val parts = range.split("-")
      val start = BigInt(parts(0))
      val end = BigInt(parts(1))
      sum += findInvalidIdsInRange(start, end).sum
    
    sum

  def solvePart2(input: String): BigInt =
    // An ID is invalid if it's made of a pattern repeated at least twice
    // Pattern length can be 1 to len/2
    def isRepeatedPattern(s: String): Boolean =
      val len = s.length
      (1 to len / 2).exists { patternLen =>
        if len % patternLen == 0 then
          val pattern = s.substring(0, patternLen)
          val repeats = len / patternLen
          repeats >= 2 && pattern * repeats == s
        else false
      }
    
    def findInvalidIdsInRangePart2(start: BigInt, end: BigInt): List[BigInt] =
      val result = scala.collection.mutable.ListBuffer[BigInt]()
      val minDigits = start.toString.length
      val maxDigits = end.toString.length
      
      for numDigits <- minDigits to maxDigits do
        // For each pattern length that divides numDigits and gives >= 2 repeats
        for patternLen <- 1 to numDigits / 2 if numDigits % patternLen == 0 do
          val repeats = numDigits / patternLen
          if repeats >= 2 then
            // Generate all patterns of length patternLen (no leading zeros)
            val minPattern = if patternLen == 1 then BigInt(0) else BigInt(10).pow(patternLen - 1)
            val maxPattern = BigInt(10).pow(patternLen) - 1
            
            for p <- minPattern to maxPattern do
              val patternStr = if patternLen == 1 then p.toString else p.toString
              val numStr = patternStr * repeats
              // Check no leading zeros in final number
              if numStr.length == numDigits && numStr.head != '0' then
                val num = BigInt(numStr)
                if num >= start && num <= end then
                  result += num
      
      result.distinct.toList
    
    val ranges = input.trim.split(",").map(_.trim).filter(_.nonEmpty)
    
    var sum = BigInt(0)
    for range <- ranges do
      val parts = range.split("-")
      val start = BigInt(parts(0))
      val end = BigInt(parts(1))
      sum += findInvalidIdsInRangePart2(start, end).sum
    
    sum

  val input =
    val resourcePath = Option(getClass.getResource("/day02.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day02.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day02.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  println(s"Day 02 Part 1: ${solvePart1(input)}")
  println(s"Day 02 Part 2: ${solvePart2(input)}")
