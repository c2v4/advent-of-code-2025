package aoc

import scala.io.Source
import scala.collection.mutable

object Day11 extends App:
  val example = """aaa: you hhh
    |you: bbb ccc
    |bbb: ddd eee
    |ccc: ddd eee fff
    |ddd: ggg
    |eee: out
    |fff: out
    |ggg: out
    |hhh: ccc fff iii
    |iii: out""".stripMargin

  def solvePart1(input: String): Long =
    val graph = mutable.Map[String, List[String]]().withDefaultValue(Nil)
    
    for line <- input.trim.linesIterator do
      val parts = line.split(": ")
      val from = parts(0)
      val to = parts(1).split(" ").toList
      graph(from) = to
    
    val memo = mutable.Map[String, Long]()
    
    def countPaths(node: String): Long =
      if node == "out" then 1L
      else memo.getOrElseUpdate(node, {
        graph(node).map(countPaths).sum
      })
    
    countPaths("you")

  def solvePart2(input: String): Long =
    // Count paths from svr to out that visit both dac and fft
    val graph = mutable.Map[String, List[String]]().withDefaultValue(Nil)
    
    for line <- input.trim.linesIterator do
      val parts = line.split(": ")
      val from = parts(0)
      val to = parts(1).split(" ").toList
      graph(from) = to
    
    // State: (current node, visited dac, visited fft)
    val memo = mutable.Map[(String, Boolean, Boolean), Long]()
    
    def countPaths(node: String, visitedDac: Boolean, visitedFft: Boolean): Long =
      val nowDac = visitedDac || node == "dac"
      val nowFft = visitedFft || node == "fft"
      
      if node == "out" then
        if nowDac && nowFft then 1L else 0L
      else
        memo.getOrElseUpdate((node, nowDac, nowFft), {
          graph(node).map(n => countPaths(n, nowDac, nowFft)).sum
        })
    
    countPaths("svr", false, false)

  val input =
    val resourcePath = Option(getClass.getResource("/day11.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day11.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day11.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  println(s"Day 11 Part 1: ${solvePart1(input)}")
  println(s"Day 11 Part 2: ${solvePart2(input)}")
