package sturdy.language.pcf

import sturdy.data.MayJoin
import sturdy.effect.{EffectList, EffectStack}
import sturdy.effect.environment.ClosableEnvironment
import sturdy.effect.failure.{Failure, FailureKind}
import sturdy.effect.userinput.UserInput
import sturdy.fix
import sturdy.values.Finite
import sturdy.values.adts.{ADTOps, TypedTop}
import sturdy.values.booleans.{BooleanBranching, BooleanOps}
import sturdy.values.closures.ClosureOps
import sturdy.values.integer.IntegerOps
import sturdy.values.ordering.{EqOps, OrderingOps}

import scala.collection.immutable.List


enum StaticErrorException extends Exception:
  case UnboundVariable(msg: String)
  case MalformedPattern(msg: String)

enum PCFFailure extends FailureKind:
  case UnboundConstructor
  case TypeError
  case NoMatchingPattern

given Finite[PCFFailure] with {}

import PCFFailure.*

trait GenericInterpreter[V, Env, J[_] <: MayJoin[_]]:

  // value operations
  val intOps: IntegerOps[Int, V]
  val boolOps: BooleanOps[V]
  val eqOps: EqOps[V, V]
  val orderingOps: OrderingOps[V, V]
  val branchOps: BooleanBranching[V, V]
  val closureOps: ClosureOps[VarID, Exp, Env, V, V]
  val adtOps: ADTOps[ConstructorID, V, V]

  // effect operations
  val failure: Failure
  val environment: ClosableEnvironment[VarID, V, Env, J]
  val input: UserInput[V]

  val effectStack: EffectStack = new EffectStack(EffectList(failure, environment, input))
  
  given EffectStack = effectStack

  // joins
  implicit def jv: J[V]

  // fixpoint
  type Fixed = Exp => V
  val fixpoint: EffectStack ?=> fix.Fixpoint[Exp, V]

  private lazy val fixed = fixpoint(eval_open)

  inline def external[A](f: Fixed ?=> A): A = f(using fixed)


  // interpreter

  private var toplevelDefs: Map[VarID, Exp] = Map()
  private var dataConstructorParameterTypes: Map[ConstructorID, Seq[Type]] = Map()

  def eval_open(e: Exp)(using Fixed): V = e match
    case Exp.Var(name) =>
      environment.lookup(name).getOrElse(
        toplevelDefs.get(name).map(eval).getOrElse(
          throw StaticErrorException.UnboundVariable(s"Variable ${name.name} is unbound")
        )
      )
    case Exp.Num(n) => intOps.integerLit(n)
    case Exp.True => boolOps.boolLit(true)
    case Exp.False => boolOps.boolLit(false)
    case Exp.BinOpApp(op, e1, e2) =>
      val v1 = eval(e1)
      val v2 = eval(e2)
      op match
        case BinOp.Add => intOps.add(v1, v2)
        case BinOp.Sub => intOps.sub(v1, v2)
        case BinOp.Mul => intOps.mul(v1, v2)
        case BinOp.Eq => eqOps.equ(v1, v2)
        case BinOp.Gt => orderingOps.gt(v1, v2)
    case Exp.Read => input.read()
    case Exp.If(cond, thn, els) =>
      val c = eval(cond)
      branchOps.boolBranch(c, eval(thn), eval(els))
    case Exp.Lam(x, _, body) =>
      val env = environment.closeEnvironment
      closureOps.closureValue(x, body, env)
    case Exp.App(fun, arg) =>
      val cl = eval(fun)
      closureOps.invokeClosure(cl) {
        case (self, x, body, env) => environment.scoped {
          val a = eval(arg)
          environment.loadClosedEnvironment(env)
          self.foreach(f => environment.bind(f, cl))
          environment.bind(x, a)
          eval(body)
        }
      }
    case Exp.Rec(f, _, Exp.Lam(x, _, body)) =>
      closureOps.recClosureValue(f, x, body, environment.closeEnvironment)
    case Exp.Rec(_, _, body) =>
      eval(body)
    case Exp.Constructor(name, arguments) =>
      adtOps.constructor(name, arguments.map(eval))
    case Exp.Match(scrutineeExpr, cases) =>
      val scrutineeValue = eval(scrutineeExpr)
      val funcs : Seq[(ConstructorID, Seq[V] => V)] = cases.map(c => c.constructor -> {
        (args : Seq[V]) =>
          if (args.size != c.parameters.size) then throw StaticErrorException.MalformedPattern("")
          environment.scoped {
            c.parameters.zip(args).foreach((x, v) => environment.bind(x, v))
            eval(c.body)
          }
      })
      adtOps.matches(scrutineeValue, funcs)

  def eval(e: Exp)(using rec: Fixed): V = rec(e)

  def evalProgram(p: Program): V = external {
    dataConstructorParameterTypes =
      for (_dataType, declarations) <- p.typeDeclarations
          ConstructorDeclaration(dataConstructor, parameterTypes) <- declarations
      yield (dataConstructor, parameterTypes)

    p.definitions.get(VarID("main")) match
      case None => throw new IllegalArgumentException(s"Program without main expression")
      case Some(exp) =>
        toplevelDefs = p.definitions
        eval(exp)
  }
