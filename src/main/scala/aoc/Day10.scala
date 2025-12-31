package aoc

import scala.io.Source
import scala.collection.mutable

object Day10 extends App:
  val example = """[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}
    |[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}
    |[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}""".stripMargin

  def parseMachine(line: String): (Array[Boolean], List[Set[Int]]) =
    val patternMatch = """\[([.#]+)\]""".r.findFirstMatchIn(line).get
    val pattern = patternMatch.group(1)
    val target = pattern.map(_ == '#').toArray
    
    val buttonMatches = """\(([0-9,]+)\)""".r.findAllMatchIn(line).toList
    val buttons = buttonMatches.map { m =>
      m.group(1).split(",").map(_.toInt).toSet
    }
    
    (target, buttons)
  
  def minPresses(target: Array[Boolean], buttons: List[Set[Int]]): Int =
    val numLights = target.length
    val numButtons = buttons.length
    
    val targetMask = target.zipWithIndex.foldLeft(0) { case (mask, (on, idx)) =>
      if on then mask | (1 << idx) else mask
    }
    
    val buttonMasks = buttons.map { button =>
      button.foldLeft(0)((mask, idx) => mask | (1 << idx))
    }.toArray
    
    val queue = mutable.Queue[(Int, Int)]()
    val visited = mutable.Set[Int]()
    
    queue.enqueue((0, 0))
    visited.add(0)
    
    while queue.nonEmpty do
      val (state, presses) = queue.dequeue()
      
      if state == targetMask then
        return presses
      
      for i <- 0 until numButtons do
        val newState = state ^ buttonMasks(i)
        if !visited.contains(newState) then
          visited.add(newState)
          queue.enqueue((newState, presses + 1))
    
    -1

  def solvePart1(input: String): Int =
    input.trim.linesIterator.map { line =>
      val (target, buttons) = parseMachine(line)
      minPresses(target, buttons)
    }.sum

  def parseMachine2(line: String): (List[Set[Int]], Array[Int]) =
    val buttonMatches = """\(([0-9,]+)\)""".r.findAllMatchIn(line).toList
    val buttons = buttonMatches.map { m =>
      m.group(1).split(",").map(_.toInt).toSet
    }
    
    val targetMatch = """\{([0-9,]+)\}""".r.findFirstMatchIn(line).get
    val target = targetMatch.group(1).split(",").map(_.toInt)
    
    (buttons, target)
  
  case class Rational(num: Long, den: Long):
    require(den != 0)
    private def gcd(a: Long, b: Long): Long = if b == 0 then a.abs else gcd(b, a % b)
    private val g = gcd(num, den)
    val n: Long = if den < 0 then -num / g else num / g
    val d: Long = den.abs / g
    
    def +(other: Rational): Rational = Rational(n * other.d + other.n * d, d * other.d)
    def -(other: Rational): Rational = Rational(n * other.d - other.n * d, d * other.d)
    def *(other: Rational): Rational = Rational(n * other.n, d * other.d)
    def /(other: Rational): Rational = Rational(n * other.d, d * other.n)
    def isZero: Boolean = n == 0
    def isInteger: Boolean = d == 1
    def toInt: Int = (n / d).toInt
    def isNonNegative: Boolean = n >= 0
  
  object Rational:
    def apply(i: Int): Rational = Rational(i.toLong, 1L)
    val zero: Rational = Rational(0)
    val one: Rational = Rational(1)

  def minPressesCounters(buttons: List[Set[Int]], target: Array[Int]): Int =
    val numCounters = target.length
    val numButtons = buttons.length
    val buttonsArr = buttons.toArray
    
    val matrix = Array.ofDim[Rational](numCounters, numButtons + 1)
    for j <- 0 until numCounters do
      for i <- 0 until numButtons do
        matrix(j)(i) = if buttonsArr(i).contains(j) then Rational.one else Rational.zero
      matrix(j)(numButtons) = Rational(target(j))
    
    var pivotRow = 0
    val pivotCols = mutable.ArrayBuffer[Int]()
    
    for col <- 0 until numButtons if pivotRow < numCounters do
      var maxRow = pivotRow
      for row <- pivotRow + 1 until numCounters do
        if !matrix(row)(col).isZero && matrix(maxRow)(col).isZero then
          maxRow = row
      
      if !matrix(maxRow)(col).isZero then
        val temp = matrix(pivotRow)
        matrix(pivotRow) = matrix(maxRow)
        matrix(maxRow) = temp
        
        val pivot = matrix(pivotRow)(col)
        for j <- col until numButtons + 1 do
          matrix(pivotRow)(j) = matrix(pivotRow)(j) / pivot
        
        for row <- 0 until numCounters if row != pivotRow do
          val factor = matrix(row)(col)
          if !factor.isZero then
            for j <- col until numButtons + 1 do
              matrix(row)(j) = matrix(row)(j) - factor * matrix(pivotRow)(j)
        
        pivotCols += col
        pivotRow += 1
    
    for row <- pivotRow until numCounters do
      if !matrix(row)(numButtons).isZero then
        return Int.MaxValue
    
    val freeVars = (0 until numButtons).filterNot(pivotCols.contains).toArray
    val numFree = freeVars.length
    
    def tryFreeVals(freeVals: Array[Int]): Option[Int] =
      val solution = Array.fill(numButtons)(Rational.zero)
      
      for (fv, idx) <- freeVars.zipWithIndex do
        solution(fv) = Rational(freeVals(idx))
      
      for (col, row) <- pivotCols.zipWithIndex do
        var val_ = matrix(row)(numButtons)
        for (fv, idx) <- freeVars.zipWithIndex do
          val_ = val_ - matrix(row)(fv) * Rational(freeVals(idx))
        solution(col) = val_
      
      if solution.forall(r => r.isInteger && r.isNonNegative) then
        Some(solution.map(_.toInt).sum)
      else
        None
    
    if numFree == 0 then
      tryFreeVals(Array()).getOrElse(Int.MaxValue)
    else
      val maxBound = target.max
      var best = Int.MaxValue
      
      numFree match
        case 1 =>
          for t0 <- 0 to maxBound do
            tryFreeVals(Array(t0)).foreach(s => best = math.min(best, s))
        case 2 =>
          for t0 <- 0 to maxBound; t1 <- 0 to maxBound do
            tryFreeVals(Array(t0, t1)).foreach(s => best = math.min(best, s))
        case 3 =>
          for t0 <- 0 to maxBound; t1 <- 0 to maxBound; t2 <- 0 to maxBound do
            tryFreeVals(Array(t0, t1, t2)).foreach(s => best = math.min(best, s))
        case _ =>
          def searchN(idx: Int, vals: Array[Int]): Unit =
            if idx == numFree then
              tryFreeVals(vals).foreach(s => best = math.min(best, s))
            else
              for t <- 0 to maxBound do
                vals(idx) = t
                searchN(idx + 1, vals)
          searchN(0, Array.fill(numFree)(0))
      
      best
  
  def solvePart2(input: String): Int =
    input.trim.linesIterator.map { line =>
      val (buttons, target) = parseMachine2(line)
      minPressesCounters(buttons, target)
    }.sum

  val input =
    val resourcePath = Option(getClass.getResource("/day10.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day10.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day10.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  println(s"Example: ${solvePart2(example)} (expected 33)")
  println(s"Day 10 Part 1: ${solvePart1(input)}")
  println(s"Day 10 Part 2: ${solvePart2(input)}")
