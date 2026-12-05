package ex3



object Solitaire extends App:

  type Cell = (Int, Int)
  type Solution = Seq[Cell]
  type FactorySolution = Solution => Iterable[Solution]

  val width: Int =  5
  val height: Int = 5

  given FactorySolution = LazyList(_)

  private val moves: List[(Int, Int)] =
    List((-3, 0), (-2, -2), (0, -3), (2, -2), (3, 0), (2, 2), (0, 3), (-2, 2))

  private def isValid(cell: Cell, solution: Solution): Boolean =
    cellInMargin(cell) && !solution.contains(cell)

  private def cellInMargin(cell: Cell): Boolean =
    cell._1 >= 0 && cell._1 < width && cell._2 >= 0 && cell._2 < height

  def placeMarks(n:Int = width * height)(using factory: FactorySolution): Iterable[Solution] = n match
    case 1 => factory(Seq((width/2, height/2)))
    case _ =>
      for
        marks <- placeMarks(n - 1) // Scala propaga `factory` da solo!
        // prendi l'ultima cella inserita (marks.head se usi ::)
        (x, y)= marks.head
        // itera su `moves` e calcola la cella candidata `next`
        (dx, dy) <- moves
        next = (x + dx, y + dy)
        if isValid(next, marks)

      yield next +: marks

  def render(solution: Solution, width: Int, height: Int): String =
    val reversed = solution.reverse
    val rows =
      for y <- 0 until height
          row = for x <- 0 until width
          number = reversed.indexOf((x, y)) + 1
          yield if number > 0 then "%-2d ".format(number) else "X  "
      yield row.mkString
    rows.mkString("\n")


  val solutions = placeMarks()

  // Stampa solo la prima soluzione (istantaneo grazie a LazyList!)
  solutions.take(1).foreach(s => println(render(s, width, height)))

  // Conta tutte le soluzioni sulla griglia 5x5
  println(s"\nTotale soluzioni: ${solutions.size}")