package sturdy.language.pcf

import sturdy.language.pcf.Declaration.{DataTypeDefinition, VariableDefinition}
import sturdy.util.Labeled
import sturdy.values.{Finite, Structural}

case class VarID(name: String)
case class ConstructorID(name: String)
case class TypeID(name: String)

enum Exp extends Labeled:
  case Var(name: VarID)
  case Num(n: Int)
  case True
  case False
  case BinOpApp(op: BinOp, e1: Exp, e2: Exp)
  case Read
  case If(cond: Exp, thn: Exp, els: Exp)
  case Lam(x: VarID, paramType: Type, body: Exp)
  case App(fun: Exp, arg: Exp)
  case Rec(f: VarID, recType: Type, body: Exp)
  case Constructor(name: ConstructorID, arguments: Seq[Exp])
  case Match(scrutinee: Exp, cases: Seq[MatchClause])

enum BinOp:
  case Add
  case Sub
  case Mul
  case Eq
  case Gt

case class MatchClause(constructor: ConstructorID, parameters: Seq[VarID], body: Exp)

enum Type:
  case Int
  case Bool
  case Function(domain: Type, codomain: Type)
  case DataType(name: TypeID)

case class ConstructorDeclaration(constructor: ConstructorID, parameterTypes: Seq[Type])
enum Declaration:
  case VariableDefinition(name: VarID, value: Exp)
  case DataTypeDefinition(name: TypeID, cases: Seq[ConstructorDeclaration])

case class Program(declarations: Seq[Declaration]):
  lazy val definitions: Map[VarID, Exp] = declarations.flatMap {
      case VariableDefinition(name, value) => Some((name, value))
      case _ => None
    }.toMap
  val typeDeclarations: Map[TypeID, Seq[ConstructorDeclaration]] = declarations.flatMap {
      case DataTypeDefinition(name, clauses) => Some((name, clauses))
      case _ => None
    }.toMap

given Finite[Exp] with {}
given Finite[VarID] with {}
given Finite[ConstructorID] with {}
given Finite[TypeID] with {}


given Structural[Exp] with {}
given Structural[VarID] with {}
given Structural[ConstructorID] with {}
given Structural[TypeID] with {}