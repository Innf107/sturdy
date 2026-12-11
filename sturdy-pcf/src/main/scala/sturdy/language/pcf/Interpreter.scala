package sturdy.language.pcf

import sturdy.data.MayJoin
import sturdy.effect.failure.Failure
import sturdy.values.adts.{ADTOps, LiftedADTOps, TypedTop}
import sturdy.values.{Combine, MaybeChanged, PartialOrder, Top, Widen, Widening}
import sturdy.values.booleans.{BooleanBranching, BooleanOps, LiftedBooleanBranching, LiftedBooleanOps}
import sturdy.values.closures.ClosureOps
import sturdy.values.closures.LiftedClosureOps
import sturdy.values.integer.IntegerOps
import sturdy.values.integer.LiftedIntegerOps
import sturdy.values.ordering.EqOps
import sturdy.values.ordering.LiftedOrderingOps
import sturdy.values.ordering.OrderingOps

trait Interpreter:

  type J[A] <: MayJoin[A]

  type VInt
  type VBoolean
  type VClosure
  type VADTConstructor
  type Env

  def topVInt: VInt
  def topVBoolean: VBoolean
  def topVClosure: VClosure
  def topVADTConstructor: VADTConstructor

  import PCFFailure.*
  enum Value:
    case TopValue
    case Int(i: VInt)
    case Bool(b: VBoolean)
    case Closure(closure: VClosure)
    case Constructor(constructor: VADTConstructor)

    def asInt(using failure: Failure): VInt = this match
      case Int(i) => i
      case TopValue => topVInt
      case _ => failure(TypeError, s"Expected Int but got $this")
    def asBool(using failure: Failure): VBoolean = this match
      case Bool(b) => b
      case TopValue => topVBoolean
      case _ => failure(TypeError, s"Expected Bool but got $this")
    def asClosure(using Failure): VClosure = this match
      case Closure(closure) => closure
      case TopValue => topVClosure
      case _ => Failure(TypeError, s"Expected Closure but got $this")
    def asConstructor(using Failure): VADTConstructor = this match
      case Constructor(constructor) => constructor
      case TopValue => topVADTConstructor
      case _ => Failure(TypeError, s"Expected ADTConstructor but got $this")

  given CombineValue[W <: Widening](using Combine[VInt, W], Combine[VBoolean, W], Combine[VClosure, W], Combine[VADTConstructor, W], Failure): Combine[Value, W] with
    override def apply(v1: Value, v2: Value): MaybeChanged[Value] = (v1, v2) match
      case (Value.Int(i1), Value.Int(i2)) => Combine(i1, i2).map(Value.Int.apply)
      case (Value.Bool(b1), Value.Bool(b2)) => Combine(b1, b2).map(Value.Bool.apply)
      case (Value.Closure(c1), Value.Closure(c2)) => Combine(c1, c2).map(Value.Closure.apply)
      case (Value.Constructor(c1), Value.Constructor(c2)) => Combine(c1, c2).map(Value.Constructor.apply)
      case (Value.TopValue, _) => MaybeChanged.Unchanged(Value.TopValue)
      case (_, Value.TopValue) => MaybeChanged.Changed(Value.TopValue)
      case _ => MaybeChanged.Changed(Value.TopValue)

  given PartialOrderValue(using PartialOrder[VInt], PartialOrder[VBoolean], PartialOrder[VClosure], PartialOrder[VADTConstructor]): PartialOrder[Value] with
    override def lteq(x: Value, y: Value): Boolean = (x, y) match
      case (_, Value.TopValue) => true
      case (Value.TopValue, _) => false
      case (Value.Int(i1), Value.Int(i2)) => PartialOrder.lteq(i1, i2)
      case (Value.Bool(b1), Value.Bool(b2)) => PartialOrder.lteq(b1, b2)
      case (Value.Closure(c1), Value.Closure(c2)) => PartialOrder.lteq(c1, c2)
      case (Value.Constructor(c1), Value.Constructor(c2)) => PartialOrder.lteq(c1, c2)
      case _ => false

  given Top[Value] with
    def top: Value = Value.TopValue

  given ValueIntegerOps(using Failure, IntegerOps[Int, VInt]): IntegerOps[Int, Value] =
    new LiftedIntegerOps(_.asInt, Value.Int.apply)
  given ValueEqOps(using Failure, EqOps[VInt, VBoolean]): EqOps[Value, Value] with
    override def equ(v1: Value, v2: Value): Value = (v1, v2) match
      case (Value.TopValue, _) | (_, Value.TopValue) => Value.TopValue
      case (Value.Int(i1), Value.Int(i2)) => Value.Bool(EqOps.equ(i1, i2))
      case _ => Failure(TypeError, s"Cannot compare $v1 and $v2")
    override def neq(v1: Value, v2: Value): Value = (v1, v2) match
      case (Value.TopValue, _) | (_, Value.TopValue) => Value.TopValue
      case (Value.Int(i1), Value.Int(i2)) => Value.Bool(EqOps.neq(i1, i2))
      case _ => Failure(TypeError, s"Cannot compare $v1 and $v2")
  given ValueOrderingOps(using Failure, OrderingOps[VInt, VBoolean]): OrderingOps[Value, Value] =
    new LiftedOrderingOps(_.asInt, Value.Bool.apply)
  given ValueBooleanOps(using Failure, BooleanOps[VBoolean]): BooleanOps[Value] =
    new LiftedBooleanOps(_.asBool, Value.Bool.apply)
  given ValueBranchOps(using Failure, BooleanBranching[VBoolean, Value]): BooleanBranching[Value, Value] =
    new LiftedBooleanBranching(_.asBool)
  given ValueClosureOps(using Failure, ClosureOps[VarID, Exp, Env, Value, VClosure]): ClosureOps[VarID, Exp, Env, Value, Value] =
    new LiftedClosureOps(_.asClosure, Value.Closure.apply)
  given ValueADTOps(using Failure, ADTOps[ConstructorID, Value, VADTConstructor]): ADTOps[ConstructorID, Value, Value] =
    new LiftedADTOps(_.asConstructor, Value.Constructor.apply)
  given ValueTypedTop(using Top[VInt], Top[VClosure], Top[VBoolean], Top[VADTConstructor]): TypedTop[Type, Value] with
    def apply(valueType: Type): Value = valueType match
      case Type.Int => Value.Int(Top.top)
      case Type.Bool => Value.Bool(Top.top)
      case Type.Function(_, _) => Value.Closure(Top.top)
      case Type.DataType(name) => Value.Constructor(Top.top)

  type Instance <: GenericInstance
  abstract class GenericInstance extends GenericInterpreter[Value, Env, J]:
    given Instance = this.asInstanceOf[Instance]
