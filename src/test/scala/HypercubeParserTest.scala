package hypercube

import org.parboiled2._
import scala.util.{Success, Failure}

class HypercubeParserTest extends munit.FunSuite {

  test("parse comments and empty lines") {
    val input = """// a comment
      |
      |/* multi
      |line */
      |
      |jdbc://test
      |""".stripMargin
    val parser = new HypercubeParser(input)
    val result = parser.File.run()
    result match {
      case Failure(e: ParseError) => println(parser.formatError(e))
      case _ =>
    }
    assert(result.isSuccess)
    assertEquals(result.get.filterNot(_ == null), Seq(JdbcDeclaration("jdbc://test", None)))
  }

  test("parse include file") {
    val input = "somefile.hdef\n"
    val parser = new HypercubeParser(input)
    val result = parser.File.run()
    result match {
      case Failure(e: ParseError) => println(parser.formatError(e))
      case _ =>
    }
    assert(result.isSuccess)
    assertEquals(result.get.filterNot(_ == null).head, IncludeFile("somefile.hdef"))
  }

  test("parse jdbc declaration") {
    val input1 = "jdbc://my-db"
    val input2 = "jdbc://my-db myConnection"
    assert(new HypercubeParser(input1).File.run().get.filterNot(_ == null).head == JdbcDeclaration("jdbc://my-db", None))
    assert(new HypercubeParser(input2).File.run().get.filterNot(_ == null).head == JdbcDeclaration("jdbc://my-db", Some("myConnection")))
  }

  test("parse from declaration") {
    val input1 = "from person"
    val input2 = "from person@jdbc1"
    val input3 = "from person@otherConnection otherDatasource"
    assert(new HypercubeParser(input1).File.run().get.filterNot(_ == null).head == FromDeclaration("person", None, None))
    assert(new HypercubeParser(input2).File.run().get.filterNot(_ == null).head == FromDeclaration("person", Some("jdbc1"), None))
    assert(new HypercubeParser(input3).File.run().get.filterNot(_ == null).head == FromDeclaration("person", Some("otherConnection"), Some("otherDatasource")))
  }

  test("parse hypercube declaration") {
    assert(new HypercubeParser("hypercube").File.run().get.filterNot(_ == null).head == HypercubeDeclaration(None))
    assert(new HypercubeParser("hypercube hypercube1").File.run().get.filterNot(_ == null).head == HypercubeDeclaration(Some("hypercube1")))
  }

  test("parse measurement declaration") {
    assert(new HypercubeParser("measurement age").File.run().get.filterNot(_ == null).head == MeasurementDeclaration("age", None))
    assert(new HypercubeParser("measurement height h").File.run().get.filterNot(_ == null).head == MeasurementDeclaration("height", Some("h")))
  }

  test("parse measurements query") {
    assert(new HypercubeParser("measurements.h").File.run().get.filterNot(_ == null).head == MeasurementsQuery("h"))
  }

  test("parse focus switch") {
    assert(new HypercubeParser("datasource1").File.run().get.filterNot(_ == null).head == FocusSwitch("datasource1"))
  }
}
