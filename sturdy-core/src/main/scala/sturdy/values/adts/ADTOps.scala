package sturdy.values.adts

import sturdy.effect.failure.{Failure, FailureKind}
import sturdy.values.Structural


trait ADTOps[Name, V, VADT](using Failure) {
  def constructor(id: Name, args: Seq[V]): VADT
  def matches(scrutinee: VADT, cases: Seq[(Name, Seq[V] => V)]): V
}

case class ADT[Name, V](name: Name, args: Seq[V])

case object NoMatchFailure extends FailureKind

given ConcreteADTOps[Name, V](using Failure) : ADTOps[Name, V, ADT[Name, V]] with
  override def constructor(id: Name, args: Seq[V]): ADT[Name, V] = ADT(id, args)
  override def matches(scrutinee: ADT[Name, V], cases: Seq[(Name, Seq[V] => V)]): V =
    cases
      .find(_._1 == scrutinee.name)
      .getOrElse(Failure(NoMatchFailure, s"No clause matches ${scrutinee.name} among $cases"))
      ._2
      (scrutinee.args)
