#!/usr/bin/env -S scala-cli shebang -S 3

//> using scala "3.3.6"
//> using dep "com.lihaoyi::mainargs:0.5.1"
import scala.compiletime.ops.double

import mainargs.*

@main(doc = "Box count test")
def boxes(@arg rows: Int = 3, @arg columns: Int = 5) = {
  println(s"Rows: $rows, Columns: $columns")
  val boxCount = rows * columns
  val prizeCount = 2

  val player1openOrder = (1 to boxCount).toArray
  println("Player 1 open order: " + player1openOrder.mkString(", "))
  val player2openOrder =
    Array(1, 6, 11, 2, 7, 12, 3, 8, 13, 4, 9, 14, 5, 10, 15)

  val iterations = 10000000
  var player1Wins = 0
  var player2Wins = 0
  var draws = 0

  for i <- 1 to iterations do
    val boxes = Array.fill(boxCount)(0)
    var i = 0
    while i < prizeCount do
      val j = scala.util.Random.between(0, boxCount)
      if (boxes(j) == 0) then
        boxes(j) = 1
        i += 1
    // println("Boxes: " + boxes.mkString(", "))

    def turn(t: Int): Unit =
      // println(s"Player 1 opening: ${player1openOrder(t)}")
      // println(s"Player 2 opening: ${player2openOrder(t)}")
      val p1box = boxes(player1openOrder(t) - 1)
      val p2box = boxes(player2openOrder(t) - 1)
      // println(s"Turn $t: Player 1: $p1box, Player 2: $p2box")
      if (p1box == 0 && p2box == 0) then turn(t + 1)
      else if p1box == 1 && p2box == 1 then draws += 1
      else if p1box == 1 then player1Wins += 1
      else player2Wins += 1
    turn(0)

  println(
    s"Player 1 wins: $player1Wins, Player 2 wins: $player2Wins, Draws: $draws"
  )
}

// Hack to make main-args work with scala-cli.
ParserForMethods(this).runOrExit(args.toIndexedSeq)
