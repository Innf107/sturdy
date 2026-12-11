package sturdy.language.pcf

import sturdy.data.{MayJoin, WithJoin, mapJoin, given}
import sturdy.effect.EffectStack
import sturdy.effect.environment.AbstractEnvironment
import sturdy.effect.failure.{CollectedFailures, Failure}
import sturdy.effect.userinput.CUserInput
import sturdy.fix.StackConfig.StackedStates
import sturdy.util.{Lazy, lazily}
import sturdy.values.adts.{ADT, ADTOps, TypedTop, given}
import sturdy.{fix, values}
import sturdy.values.{Combine, Finite, Join, MaybeChanged, PartialOrder, Structural, Top, Topped, Widen, Widening, given}
import sturdy.values.booleans.{BooleanBranching, BooleanOps, given}
import sturdy.values.closures.{Closure, ClosureOps, given}
import sturdy.values.integer.{IntegerOps, given}
import sturdy.values.ordering.{EqOps, OrderingOps, given}

object ConstantInterpreter extends Interpreter:
  override type J[A] = WithJoin[A]
  override type VInt = Topped[Int]
  override type VBoolean = Topped[Boolean]
  override type VADTConstructor = Topped[ADT[ConstructorID, Value]]
  override type Env = Map[VarID, Value]
  override type VClosure = Topped[Closure[VarID, Exp, Env]]

  given Structural[Env] with {}

  override def topVInt: Topped[Int] = Topped.Top
  override def topVBoolean: Topped[Boolean] = Topped.Top
  override def topVClosure: Topped[Closure[VarID, Exp, Map[VarID, Value]]] = Topped.Top
  override def topVADTConstructor: Topped[ADT[ConstructorID, ConstantInterpreter.Value]] = Topped.Top

  class Instance(nextInput: () => Value) extends GenericInstance:
    override def jv: J[Value] = implicitly

    given Lazy[Join[Value]] = lazily(implicitly)
    given Lazy[Widen[Value]] = lazily(implicitly)

    override val failure: CollectedFailures[PCFFailure] = new CollectedFailures[PCFFailure]

    given Failure = failure

    override val intOps: IntegerOps[Int, Value] = implicitly
    override val boolOps: BooleanOps[Value] = implicitly
    override val eqOps: EqOps[Value, Value] = implicitly
    override val orderingOps: OrderingOps[Value, Value] = implicitly
    override val branchOps: BooleanBranching[Value, Value] = implicitly
    override val closureOps: ClosureOps[VarID, Exp, Env, Value, Value] = implicitly
    override val adtOps: ADTOps[ConstructorID, Value, Value] = implicitly

    override val input: CUserInput[Value] = new CUserInput(nextInput)
    override val environment = new AbstractEnvironment[VarID, Value](Map.empty)

    override val fixpoint =
      fix.filter[Exp, Value](_.isInstanceOf[Exp.App],
        fix.notContextSensitive(
          fix.iter.innermost[Exp, Value, Unit](StackedStates())
        )
      ).fixpoint
