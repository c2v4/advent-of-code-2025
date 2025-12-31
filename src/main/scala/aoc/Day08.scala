package aoc

import scala.io.Source

object Day08 extends App:
  val example = """162,817,812
    |57,618,57
    |906,360,560
    |592,479,940
    |352,342,300
    |466,668,158
    |542,29,236
    |431,825,988
    |739,650,466
    |52,470,668
    |216,146,977
    |819,987,18
    |117,168,530
    |805,96,715
    |346,949,466
    |970,615,88
    |941,993,340
    |862,61,35
    |984,92,344
    |425,690,689""".stripMargin

  case class Point(x: Long, y: Long, z: Long)
  
  class UnionFind(n: Int):
    private val parent = Array.tabulate(n)(identity)
    private val rank = Array.fill(n)(0)
    private val size = Array.fill(n)(1)
    
    def find(x: Int): Int =
      if parent(x) != x then
        parent(x) = find(parent(x))
      parent(x)
    
    def union(x: Int, y: Int): Boolean =
      val px = find(x)
      val py = find(y)
      if px == py then false
      else
        if rank(px) < rank(py) then
          parent(px) = py
          size(py) += size(px)
        else if rank(px) > rank(py) then
          parent(py) = px
          size(px) += size(py)
        else
          parent(py) = px
          size(px) += size(py)
          rank(px) += 1
        true
    
    def getCircuitSizes: List[Int] =
      (0 until parent.length)
        .filter(i => find(i) == i)
        .map(size(_))
        .toList

  def distanceSquared(p1: Point, p2: Point): Long =
    val dx = p1.x - p2.x
    val dy = p1.y - p2.y
    val dz = p1.z - p2.z
    dx * dx + dy * dy + dz * dz

  def solvePart1(input: String, numConnections: Int): Long =
    val points = input.trim.linesIterator.map { line =>
      val Array(x, y, z) = line.split(",").map(_.toLong)
      Point(x, y, z)
    }.toArray
    
    val n = points.length
    
    val pairs = for
      i <- 0 until n
      j <- i + 1 until n
    yield (i, j, distanceSquared(points(i), points(j)))
    
    val sortedPairs = pairs.sortBy(_._3)
    
    val uf = new UnionFind(n)
    var connectionsMade = 0
    var idx = 0
    
    while connectionsMade < numConnections && idx < sortedPairs.length do
      val (i, j, _) = sortedPairs(idx)
      uf.union(i, j)
      connectionsMade += 1
      idx += 1
    
    val sizes = uf.getCircuitSizes.sorted.reverse
    sizes.take(3).map(_.toLong).product

  def solvePart2(input: String, numConnections: Int): Long =
    // Connect until all junction boxes are in one circuit
    // Return product of X coords of the last pair that causes full unification
    val points = input.trim.linesIterator.map { line =>
      val Array(x, y, z) = line.split(",").map(_.toLong)
      Point(x, y, z)
    }.toArray
    
    val n = points.length
    
    // Generate all pairs sorted by distance
    val pairs = for
      i <- 0 until n
      j <- i + 1 until n
    yield (i, j, distanceSquared(points(i), points(j)))
    
    val sortedPairs = pairs.sortBy(_._3)
    
    val uf = new UnionFind(n)
    var lastPair = (0, 0)
    var components = n
    var idx = 0
    
    // Keep connecting until we have just one component
    while components > 1 && idx < sortedPairs.length do
      val (i, j, _) = sortedPairs(idx)
      if uf.find(i) != uf.find(j) then
        uf.union(i, j)
        components -= 1
        lastPair = (i, j)
      idx += 1
    
    points(lastPair._1).x * points(lastPair._2).x

  val input =
    val resourcePath = Option(getClass.getResource("/day08.txt"))
      .orElse(Option(getClass.getClassLoader.getResource("day08.txt")))
    val fileContent = resourcePath match
      case Some(url) => Source.fromURL(url).mkString
      case None =>
        val file = new java.io.File("src/main/resources/day08.txt")
        if file.exists() then Source.fromFile(file).mkString else ""
    val resource = fileContent
    if resource.trim.isEmpty then example else resource

  val numConnections = if input.linesIterator.size > 100 then 1000 else 10
  println(s"Day 08 Part 1: ${solvePart1(input, numConnections)}")
  println(s"Day 08 Part 2: ${solvePart2(input, numConnections)}")
