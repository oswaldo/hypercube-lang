package hypercube

import scala.io.Source
import scala.util.{Failure, Success}
import java.io.File
import org.parboiled2.ParseError

object Main {
  def main(args: Array[String]): Unit = {
    if (args.isEmpty) {
      println("Usage: sbt \"run <filename.hdef>\"")
      sys.exit(1)
    }

    val filename = args(0)
    val file = new File(filename)

    if (!file.exists()) {
      println(s"Error: File $filename does not exist.")
      sys.exit(1)
    }

    val input = Source.fromFile(file).mkString
    val parser = new HypercubeParser(input)
    val result = parser.File.run()

    result match {
      case Success(nodes) =>
        println(s"Successfully parsed $filename. Compiling...")
        val compiler = new Compiler()
        compiler.compile(nodes)
      case Failure(e: ParseError) =>
        println(s"Failed to parse $filename:")
        println(parser.formatError(e))
      case Failure(e) =>
        println(s"An unexpected error occurred:")
        e.printStackTrace()
    }
  }
}
