package aoc

import scala.io.Source

object Day01 extends App:
  val example = """L68
    |L30
    |R48
    |L5
    |R60
    |L55
    |L1
    |L99
    |R14
    |L82""".stripMargin

  def parse(input: String): List[(Char, Int)] =
    input.trim.linesIterator.map { line =>
      (line.head, line.tail.toInt)
    }.toList

  def solvePart1(input: String): Int =
    val rotations = parse(input)
    
    var position = 50
    var zeroCount = 0
    
    for (direction, distance) <- rotations do
      position = direction match
        case 'L' => ((position - distance) % 100 + 100) % 100
        case 'R' => (position + distance) % 100
      
      if position == 0 then zeroCount += 1
    
    zeroCount

  def solvePart2(input: String): Int =
    val rotations = parse(input)
    
    var position = 50
    var zeroCount = 0
    
    for (direction, distance) <- rotations do
      // Count how many times we pass through 0 during this rotation
      direction match
        case 'L' =>
          // Moving left (counter-clockwise): position decreases
          // We pass 0 if we cross from positive to negative (mod 100)
          // Number of times = how many full 100s we cover plus crossing 0
          val newPos = ((position - distance) % 100 + 100) % 100
          // If we move left by 'distance', we pass 0 every time we go below 0
          // From position, going left by distance: we pass 0 if position < distance
          // and we pass it (distance - position - 1) / 100 + 1 times if position < distance
          if distance > 0 then
            // positions we pass through: position-1, position-2, ..., position-distance (mod 100)
            // we pass 0 when position - k ≡ 0 (mod 100) for k in 1..distance
            // i.e., k ≡ position (mod 100) and 1 <= k <= distance
            // k = position, position + 100, position + 200, ... while k <= distance
            val firstZero = if position == 0 then 100 else position
            val timesThrough = if firstZero <= distance then 1 + (distance - firstZero) / 100 else 0
            zeroCount += timesThrough
          position = newPos
        case 'R' =>
          // Moving right (clockwise): position increases
          val newPos = (position + distance) % 100
          if distance > 0 then
            // positions we pass through: position+1, position+2, ..., position+distance (mod 100)
            // we pass 0 when position + k ≡ 0 (mod 100) for k in 1..distance
            // i.e., k ≡ -position ≡ 100-position (mod 100) and 1 <= k <= distance
            val firstZero = if position == 0 then 100 else (100 - position)
            val timesThrough = if firstZero <= distance then 1 + (distance - firstZero) / 100 else 0
            zeroCount += timesThrough
          position = newPos
    
    zeroCount

  // Read from resource file, fall back to example if empty or missing
  val input =
    val resourcePath = Option(getClass.getResource("/day01.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day01.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day01.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    if fileContent.trim.isEmpty then example else fileContent

  println(s"Day 01 Part 1: ${solvePart1(input)}")
  println(s"Day 01 Part 2: ${solvePart2(input)}")
