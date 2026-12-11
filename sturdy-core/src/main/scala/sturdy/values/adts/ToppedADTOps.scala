package sturdy.values.adts

import sturdy.data.{MakeJoined, mapJoin}
import sturdy.effect.EffectStack
import sturdy.effect.failure.Failure
import sturdy.util.Lazy
import sturdy.values
import sturdy.values.{Join, MaybeChanged, Top, Topped, Widen}

given ToppedADTOps[Name, V, VADT](using ops: ADTOps[Name, V, VADT], top: Top[V])(using Failure, EffectStack, Join[V]) : ADTOps[Name, V, Topped[VADT]] with
  override def constructor(id: Name, args: Seq[V]): Topped[VADT] = Topped.Actual(ops.constructor(id, args))
  override def matches(scrutinee: Topped[VADT], cases: Seq[(Name, Seq[V] => V)]): V = scrutinee match {
    case Topped.Top => mapJoin(cases, c => c._2(LazyList.continually(top.top)))
    case Topped.Actual(v) => ops.matches(v, cases)
  }


given JoinToppedADTConstructor[Name, V](using join: Lazy[Join[V]]) : Join[Topped[ADT[Name, V]]] with
  def apply(c1: Topped[ADT[Name, V]], c2: Topped[ADT[Name, V]]): MaybeChanged[Topped[ADT[Name, V]]] = {
    (c1, c2) match
      case (Topped.Actual(c1), Topped.Actual(c2)) if c1.name == c2.name =>
        val name = c1.name
        val maybeChangedArguments = c1.args.zip(c2.args).map(join.force.apply)
        val hasChanged = maybeChangedArguments.exists(_.hasChanged)
        val arguments = maybeChangedArguments.map(_.get)
        if hasChanged then
          MaybeChanged.Changed(Topped.Actual(ADT(name, arguments)))
        else
          MaybeChanged.Unchanged(Topped.Actual(ADT(name, arguments)))
      case (Topped.Top, Topped.Top) => MaybeChanged.Unchanged(Topped.Top)
      case _ => MaybeChanged.Changed(Topped.Top)
  }

given WidenToppedADTConstructor[Name, V](using Lazy[Widen[V]]) : Widen[Topped[ADT[Name, V]]] with
  def apply(c1: Topped[ADT[Name, V]], c2: Topped[ADT[Name, V]]): MaybeChanged[Topped[ADT[Name, V]]] = {
    (c1, c2) match
      case (Topped.Top, Topped.Top) => MaybeChanged.Unchanged(Topped.Top)
      case _ => MaybeChanged.Changed(Topped.Top)
  }