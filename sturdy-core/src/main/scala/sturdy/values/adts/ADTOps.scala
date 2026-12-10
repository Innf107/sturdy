package sturdy.values.adts

import sturdy.data
import sturdy.data.MayJoin
import sturdy.data.MayJoin.NoJoin
import sturdy.effect.failure.{Failure, FailureKind}


trait ADTOps[Name, V, VADT](using Failure) {
  def constructor(id: Name, args: Seq[V]): VADT
  def matches(scrutinee: VADT, cases: Seq[(Name, Seq[V] => V)]): V
}

case class ADT[Name, V](name: Name, args: Seq[V])

case object NoMatchFailure extends FailureKind

given ConcreteADTConstructorOps[V](using Failure) : ADTOps[String, V, ADT[String, V]] with
  override def constructor(id: String, args: Seq[V]): ADT[String, V] = ADT(id, args)
  override def matches(scrutinee: ADT[String, V], cases: Seq[(String, Seq[V] => V)]): V =
    cases
      .find(_._1 == scrutinee.name)
      .getOrElse(Failure(NoMatchFailure, s"No clause matches ${scrutinee.name} among $cases"))
      ._2
      (scrutinee.args)
