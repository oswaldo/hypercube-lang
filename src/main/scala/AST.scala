package hypercube

sealed trait ASTNode

// Represent a file inclusion
case class IncludeFile(filename: String) extends ASTNode

// Represent a JDBC connection declaration
// e.g. jdbc://... [name]
case class JdbcDeclaration(connectionString: String, name: Option[String]) extends ASTNode

// Represent a from instruction
// e.g. from table[@jdbcName] [name]
case class FromDeclaration(tableName: String, jdbcName: Option[String], name: Option[String]) extends ASTNode

// Switch focus to a previously defined name
case class FocusSwitch(name: String) extends ASTNode

// Start declaration of a hypercube
// e.g. hypercube
case class HypercubeDeclaration(name: Option[String] = None) extends ASTNode // name could be optional or implicitly hypercube1

// Measurement declaration
// e.g. measurement age
// e.g. measurement height h
case class MeasurementDeclaration(column: String, name: Option[String]) extends ASTNode

// Measurements query
// e.g. measurements.h
case class MeasurementsQuery(measurementName: String) extends ASTNode
