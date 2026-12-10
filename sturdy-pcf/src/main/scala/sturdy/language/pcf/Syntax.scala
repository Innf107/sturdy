package sturdy.language.pcf

import sturdy.language.pcf.Declaration.{DataTypeDefinition, VariableDefinition}
import sturdy.util.Labeled
import sturdy.values.Finite

enum Exp extends Labeled:
  case Var(name: String)
  case Num(n: Int)
  case True
  case False
  case BinOpApp(op: BinOp, e1: Exp, e2: Exp)
  case Read
  case If(cond: Exp, thn: Exp, els: Exp)
  case Lam(x: String, paramType: Type, body: Exp)
  case App(fun: Exp, arg: Exp)
  case Rec(f: String, recType: Type, body: Exp)
  case Constructor(name: String, arguments: Seq[Exp])
  case Match(scrutinee: Exp, cases: Seq[MatchClause])

enum BinOp:
  case Add
  case Sub
  case Mul
  case Eq
  case Gt

case class MatchClause(constructor: String, parameters: Seq[String], body: Exp)

enum Type:
  case Int
  case Bool
  case Function(domain: Type, codomain: Type)
  case DataType(name: String)

case class ConstructorDeclaration(constructor: String, parameterTypes: Seq[Type])
enum Declaration:
  case VariableDefinition(name: String, value: Exp)
  case DataTypeDefinition(name: String, cases: Seq[ConstructorDeclaration])

case class Program(declarations: Seq[Declaration]):
  lazy val definitions: Map[String, Exp] = declarations.flatMap {
      case VariableDefinition(name, value) => Some((name, value))
      case _ => None
    }.toMap
  val typeDeclarations: Map[String, Seq[ConstructorDeclaration]] = declarations.flatMap {
      case DataTypeDefinition(name, clauses) => Some((name, clauses))
      case _ => None
    }.toMap

given Finite[Exp] with {}