package hypercube

import scala.collection.mutable

// Models for our compiler's internal state
case class JdbcConnection(name: String, connectionString: String)
case class DataSource(name: String, table: String, jdbc: Option[JdbcConnection])
case class Measurement(name: String, column: String, datasource: Option[DataSource])
case class Hypercube(name: String)

class Compiler {

  var jdbcCount = 1
  var dsCount = 1

  val jdbcs = mutable.Map[String, JdbcConnection]()
  val datasources = mutable.Map[String, DataSource]()
  val measurements = mutable.Map[String, Measurement]()
  val hypercubes = mutable.Map[String, Hypercube]()

  var focusedJdbc: Option[JdbcConnection] = None
  var focusedDatasource: Option[DataSource] = None
  var focusedHypercube: Option[Hypercube] = None

  def compile(nodes: Seq[ASTNode]): Unit = {
    nodes.filterNot(_ == null).foreach {
      case IncludeFile(filename) =>
        println(s"[Info] Including file: $filename (Content inlining would happen here)")

      case JdbcDeclaration(connStr, nameOpt) =>
        val name = nameOpt.getOrElse {
          val n = s"jdbc$jdbcCount"
          jdbcCount += 1
          n
        }
        val jdbc = JdbcConnection(name, connStr)
        jdbcs(name) = jdbc
        focusedJdbc = Some(jdbc)
        println(s"[Success] Established JDBC connection '$name' to $connStr")

      case FromDeclaration(table, jdbcNameOpt, nameOpt) =>
        val jdbcOpt = jdbcNameOpt.flatMap(jdbcs.get).orElse(focusedJdbc)
        if (jdbcOpt.isEmpty) {
          println(s"[Warning] Instruction 'from $table' could not be run: no JDBC connection in focus or specified.")
        } else {
          val name = nameOpt.getOrElse {
            val n = s"datasource$dsCount"
            dsCount += 1
            n
          }
          val ds = DataSource(name, table, jdbcOpt)
          datasources(name) = ds
          focusedDatasource = Some(ds)
          println(s"[Success] Created datasource '$name' for table '$table' using JDBC '${jdbcOpt.get.name}'")
        }

      case HypercubeDeclaration(nameOpt) =>
        val name = nameOpt.getOrElse("hypercube1")
        val hc = Hypercube(name)
        hypercubes(name) = hc
        focusedHypercube = Some(hc)
        println(s"[Success] Started declaration of hypercube '$name'")

      case MeasurementDeclaration(column, nameOpt) =>
        val name = nameOpt.getOrElse(column)
        if (focusedDatasource.isEmpty) {
           println(s"[Warning] Instruction 'measurement $column' could not be run: no datasource in focus.")
        } else {
          val m = Measurement(name, column, focusedDatasource)
          measurements(name) = m
          println(s"[Success] Created measurement '$name' on column '$column' from datasource '${focusedDatasource.get.name}'")
        }

      case FocusSwitch(name) =>
        if (datasources.contains(name)) {
          focusedDatasource = Some(datasources(name))
          println(s"[Success] Switched focus to datasource '$name'")
        } else if (jdbcs.contains(name)) {
          focusedJdbc = Some(jdbcs(name))
          println(s"[Success] Switched focus to JDBC '$name'")
        } else if (hypercubes.contains(name)) {
          focusedHypercube = Some(hypercubes(name))
          println(s"[Success] Switched focus to hypercube '$name'")
        } else {
          println(s"[Warning] Could not switch focus: instance '$name' not found.")
        }

      case MeasurementsQuery(mName) =>
        if (measurements.contains(mName)) {
          val m = measurements(mName)
          val dsName = m.datasource.map(_.name).getOrElse("Unknown")
          val tableName = m.datasource.map(_.table).getOrElse("Unknown")
          val jdbcName = m.datasource.flatMap(_.jdbc).map(_.name).getOrElse("Unknown")
          println(s"[Result] Querying first 10 measurements for '$mName': column '${m.column}' from datasource '$dsName' (table '$tableName') on JDBC '$jdbcName'")
        } else {
          println(s"[Warning] Could not run query: measurement '$mName' not found.")
        }
    }
  }
}
