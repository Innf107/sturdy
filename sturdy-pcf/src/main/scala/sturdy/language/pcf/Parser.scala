package sturdy.language.pcf

import cats.parse.{Numbers, Parser as P, Parser0 as P0}

import scala.language.implicitConversions

/**
 *  Parser for TIP programs, adapted for cats-parse from https://github.com/cs-au-dk/TIP/blob/master/src/tip/parser/TipParser.scala
 */
object Parser:

  def parse(source: String): Program =
    program.parseAll(source) match
      case Right(p) => p
      case Left(err) => throw new IllegalArgumentException(s"Parse error at ${source.slice(err.failedAtOffset, err.failedAtOffset+10)}: $err")

  /* LEXICAL */

  val lineComment: P[Unit] = P.string("//") *> P.charsWhile0(c => c != '\n' && c != '\r').void
  val blockComment: P[Unit] = P.string("/*") *> P.recursive[Unit](rec =>
    P.product01(P.charsWhile0(c => c != '*').void, P.string("*/") | P.char('*') ~ rec).void
  )
  val comment: P[Unit] = lineComment | blockComment
  val whitespace: P[Unit] = P.charIn(" \t\r\n").void | comment
  val whitespaces0: P0[Unit] = whitespace.rep0.void

  def spaced[A](p: P[A]): P[A] =
    p <* whitespaces0

  object LanguageKeywords {
    val KIF = "if"
    val KTHEN = "then"
    val KELSE = "else"
    val KTRUE = "true"
    val KFALSE = "false"
    val KLAM = "lam"
    val KREC = "rec"
    val KREAD = "read"
    val KCASE = "case"
    val KOF = "of"
    val KDATA = "data"
  }
  import LanguageKeywords.*

  private val keywords = Set(
    KIF,
    KTHEN,
    KELSE,
    KTRUE,
    KFALSE,
    KLAM,
    KREC,
    KREAD,
    KCASE,
    KOF,
    KDATA,
  )

  private val typeKeywords = Set("Int", "Bool")

  def keyword(s: String): P[Unit] =
    spaced((P.string(s) *> P.not(letterDigit)).backtrack)

  val lowerLetter: P[Unit] = P.charIn('a' to 'z').void
  val upperLetter: P[Unit] = P.charIn('A' to 'Z').void
  val digit: P[Unit] = P.charIn('0' to '9').void
  val letterDigit: P[Unit] = P.charIn(('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9')).void

  /** Variable identifiers: start with a lowercase letter. */
  val lowerId: P[VarID] =
    (lowerLetter ~ letterDigit.rep0)
      .string
      .filter(s => !keywords.contains(s)).backtrack.map(VarID.apply)

  /** Type / identifiers (including constructors): start with an uppercase letter. */
  val upperId: P[String] =
    (upperLetter ~ letterDigit.rep0)
      .string
      .filter(s => !typeKeywords.contains(s)).backtrack

  val identifier: P[VarID] = spaced(lowerId)
  val typeName: P[String] = spaced(upperId)

  def inParens[A](p: P0[A]): P[A] =
    op('(') *> p <* op(')')

  def inBraces[A](p: P0[A]): P[A] =
    op('{') *> p <* op('}')

  def inBrackets[A](p: P0[A]): P[A] =
    op('[') *> p <* op(']')

  def list0[A](p: P[A]): P0[List[A]] =
    p.repSep0(op(','))

  def list[A](p: P[A]): P[List[A]] =
    p.repSep(op(',')).map(_.toList)

  val semi: P[Unit] =
    op(';')

  def op(c: Char): P[Unit] =
    spaced(P.char(c))

  def op(s: String): P[Unit] =
    spaced(P.string(s))

  /* STRUCTURAL */

  private val maybeBinOp: ((Exp, Option[Exp => Exp])) => Exp = {
    case (e1, None) => e1
    case (e1, Some(f)) => f(e1)
  }

  private def leftAssoc(operand: P[Exp], operator: P[BinOp]): P[Exp] =
    (operand ~ (operator ~ operand).rep0).map { (first, rest) =>
      rest.foldLeft(first) { case (left, (binOp, right)) => Exp.BinOpApp(binOp, left, right) }
    }

  private val recExpression = P.defer(expression)

  val variable: P[Exp] = identifier.map(Exp.Var.apply)

  lazy val caseExpression: P[Exp] =
    (keyword(KCASE) *> recExpression ~ (keyword(KOF) *> inBraces(list0(
      (typeName ~ inBrackets(list0(identifier)) ~ (op("->") *> recExpression))
        .map(tuple => {
          val ((constructor, parameters), body) = tuple
          MatchClause(ConstructorID(constructor), parameters, body)
        })
    )))).map(Exp.Match.apply)

  /** Expressions that can be applied to arguments. */
  lazy val primary: P[Exp] =
    variable |
      keyword(KTRUE).as(Exp.True) |
      keyword(KFALSE).as(Exp.False) |
      (keyword(KREAD) *> inParens(P.unit)).as(Exp.Read) |
      (keyword(KLAM) *> (identifier ~ (op(':') *> type_) ~ (op('.') *> recExpression)))
        .map { case ((x, t), body) => Exp.Lam(x, t, body) } |
      (keyword(KREC) *> (identifier ~ (op(':') *> type_) ~ (op('.') *> recExpression)))
        .map { case ((f, t), body) => Exp.Rec(f, t, body) } |
      (keyword(KIF) *> ((inParens(recExpression) ~ (keyword(KTHEN) *> recExpression)) ~ (keyword(KELSE) *> recExpression)))
        .map { case ((c, t), e) => Exp.If(c, t, e) } |
      spaced(Numbers.signedIntString.map(s => Exp.Num(s.toInt))) |
      caseExpression |
      inParens(recExpression) |
      (typeName ~ inBrackets(list0(recExpression))).backtrack.map((name, args) => Exp.Constructor(ConstructorID(name), args))

  /** A primary expression followed by any number of parenthesized arguments: `f(x)(y)`, `(lam x. x)(5)`. */
  lazy val atom: P[Exp] =
    (primary ~ inParens(recExpression).rep0).map { (fun, args) =>
      args.foldLeft(fun)(Exp.App.apply)
    }

  lazy val term: P[Exp] =
    leftAssoc(atom, op('*').as(BinOp.Mul))

  lazy val operation: P[Exp] =
    leftAssoc(term, op('+').as(BinOp.Add) | op('-').as(BinOp.Sub))

  lazy val expression: P[Exp] =
    (operation ~ (
      (op('>') *> P.defer(expression)).map(e2 => Exp.BinOpApp(BinOp.Gt, _, e2)) |
        (op("==") *> P.defer(expression)).map(e2 => Exp.BinOpApp(BinOp.Eq, _, e2))
      ).?).map(maybeBinOp)

  lazy val baseType: P[Type] =
    keyword("Int").as(Type.Int) |
      keyword("Bool").as(Type.Bool) |
      typeName.map(TypeID.apply).map(Type.DataType.apply) |
      inParens(P.defer(type_))

  lazy val type_ : P[Type] =
    (baseType ~ (op("->") *> P.defer(type_)).?).map {
      case (left, None) => left
      case (left, Some(right)) => Type.Function(left, right)
    }

  val constructorDeclaration: P[ConstructorDeclaration] =
    (typeName ~ inBrackets(list0(type_))).map((name, typeArgs) => ConstructorDeclaration(ConstructorID(name), typeArgs))


  val declaration: P[Declaration] =
    (identifier ~ (op('=').backtrack *> expression)).map(Declaration.VariableDefinition.apply)
      | (keyword(KDATA) *> typeName ~ (op('=') *> inBraces(list0(constructorDeclaration)))).map((name, constructors) => Declaration.DataTypeDefinition(TypeID(name), constructors))

  val program: P0[Program] =
    whitespaces0 *> declaration.rep0.map(Program.apply) <* P.end