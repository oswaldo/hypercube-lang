package hypercube

class CompilerTest extends munit.FunSuite {
  test("Compiler executes properly") {
    val compiler = new Compiler()
    compiler.compile(Seq(
      JdbcDeclaration("jdbc://testdb", Some("jdbc1")),
      FromDeclaration("users", Some("jdbc1"), Some("ds1")),
      HypercubeDeclaration(Some("cube1")),
      FocusSwitch("ds1"),
      MeasurementDeclaration("age", None),
      MeasurementsQuery("age")
    ))
    assertEquals(compiler.jdbcs.size, 1)
    assertEquals(compiler.datasources.size, 1)
    assertEquals(compiler.measurements.size, 1)
    assertEquals(compiler.hypercubes.size, 1)
  }
}
