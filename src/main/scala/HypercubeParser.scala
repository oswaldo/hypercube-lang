package hypercube

import org.parboiled2._

class HypercubeParser(val input: ParserInput) extends Parser {

  def File: Rule1[Seq[ASTNode]] = rule {
    WsOrNl ~ zeroOrMore(Statement).separatedBy(WsOrNl) ~ WsOrNl ~ EOI
  }

  def Statement: Rule1[ASTNode] = rule {
    Ws ~ (
      CommentRule ~> (() => null: ASTNode) |
      IncludeFileRule |
      JdbcDeclarationRule |
      FromDeclarationRule |
      MeasurementDeclarationRule |
      MeasurementsQueryRule |
      HypercubeDeclarationRule |
      FocusSwitchRule
    ) ~ Ws
  }

  def IncludeFileRule: Rule1[IncludeFile] = rule {
    capture(oneOrMore(noneOf(" \t\r\n.")) ~ ".hdef") ~> IncludeFile.apply _
  }

  def JdbcDeclarationRule: Rule1[JdbcDeclaration] = rule {
    "jdbc://" ~ capture(oneOrMore(noneOf(" \t\r\n"))) ~
      optional(Ws ~ capture(Identifier)) ~>
      ((connStr: String, name: Option[String]) => JdbcDeclaration("jdbc://" + connStr, name))
  }

  def FromDeclarationRule: Rule1[FromDeclaration] = rule {
    "from" ~ ch(' ') ~ Ws ~ capture(Identifier) ~ optional("@" ~ capture(Identifier)) ~ optional(Ws ~ capture(Identifier)) ~>
      ((table: String, jdbc: Option[String], name: Option[String]) => FromDeclaration(table, jdbc, name))
  }

  def MeasurementDeclarationRule: Rule1[MeasurementDeclaration] = rule {
    "measurement" ~ ch(' ') ~ Ws ~ capture(Identifier) ~ optional(Ws ~ capture(Identifier)) ~>
      ((column: String, name: Option[String]) => MeasurementDeclaration(column, name))
  }

  def MeasurementsQueryRule: Rule1[MeasurementsQuery] = rule {
    "measurements." ~ capture(Identifier) ~> MeasurementsQuery.apply _
  }

  def HypercubeDeclarationRule: Rule1[HypercubeDeclaration] = rule {
    "hypercube" ~ optional(Ws ~ capture(Identifier)) ~>
      ((name: Option[String]) => HypercubeDeclaration(name))
  }

  def FocusSwitchRule: Rule1[FocusSwitch] = rule {
    capture(Identifier) ~> FocusSwitch.apply _
  }

  def CommentRule: Rule0 = rule {
    LineComment | MultiLineComment
  }

  def LineComment: Rule0 = rule {
    "//" ~ zeroOrMore(noneOf("\n\r")) ~ optional("\r") ~ optional("\n")
  }

  def MultiLineComment: Rule0 = rule {
    "/*" ~ zeroOrMore(!("*/") ~ ANY) ~ "*/"
  }

  def Identifier: Rule0 = rule {
    CharPredicate.Alpha ~ zeroOrMore(CharPredicate.AlphaNum | ch('_'))
  }

  def Ws: Rule0 = rule {
    zeroOrMore(anyOf(" \t"))
  }

  def WsOrNl: Rule0 = rule {
    zeroOrMore(anyOf(" \t\r\n") | CommentRule)
  }
}
