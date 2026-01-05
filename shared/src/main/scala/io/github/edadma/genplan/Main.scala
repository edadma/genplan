package io.github.edadma.genplan

import io.github.edadma.csv.CSVRead

import scala.annotation.tailrec
import scala.language.postfixOps

@main def run(args: String*): Unit = {
  val data  = CSVRead.fromFile("word-counts.csv").get
  val words = data drop 1 map (l => (l(0), (l(1).toDouble + l(2).toDouble + l(3).toDouble + l(4).toDouble) / 4))
  val total = words map (_._2) sum
  val daily = total / 365

  def reading(day: Int, chap: String): Unit = println(s"$day: $chap")

  @tailrec
  def generate(wordsList: Seq[(String, Double)], day: Int, cumulative: Double = 0): Unit =
    wordsList match {
      case (chap, count) :: tail =>
        if cumulative >= daily then
          reading(day, chap)
          generate(tail, day + 1, cumulative - daily + count)
        else
          generate(tail, day, cumulative + count)
      case Nil =>
    }
  end generate

  println(words take 3)
  println(total)
  reading(1, "Genesis 1")
  generate(words, 2)
}
