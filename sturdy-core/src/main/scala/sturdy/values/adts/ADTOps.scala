package sturdy.values.adts

import sturdy.data.MayJoin
import sturdy.effect.environment.Environment
import sturdy.effect.failure.{Failure, FailureKind}
import sturdy.values.{Combine, Widening}

case class ADTConstructor[Name, +V](name: Name, arguments: Seq[V])

object MatchFailure extends FailureKind

trait ADTConstructorOps[Name, V, VADTConstructor] {
  def constructor(constructor: ADTConstructor[Name, V]): VADTConstructor
}

trait ADTMatching[Name, V, VType, VADTConstructor, R] {
  // All parameters should be bound in the environment before evaluating ifMatches
  def matches[J[_] <: MayJoin[_]](scrutinee: VADTConstructor,
                                  matchedName: Name,
                                  matchedParameters: Seq[(Name, VType)],
                                  environment: Environment[Name, V, J],
                                  ifMatches: => R,
                                  otherwise: => R): R

  def matchFailure(): R
}

given ConcreteADTConstructorOps[Name, V]: ADTConstructorOps[Name, V, ADTConstructor[Name, V]] with
  override def constructor(constructor: ADTConstructor[Name, V]): ADTConstructor[Name, V] =
    constructor

given ConcreteADTMatching[V, VType, R](using Failure): ADTMatching[String, V, VType, ADTConstructor[String, V], R] with
  override def matches[J[_] <: MayJoin[_]](scrutinee: ADTConstructor[String, V],
                                           matchedName: String,
                                           matchedParameters: Seq[(String, VType)],
                                           environment: Environment[String, V, J],
                                           ifMatches: => R,
                                           otherwise: => R): R = {
    val ADTConstructor(scrutineeName, scrutineeArguments) = scrutinee
    if scrutineeName == matchedName then
      environment.scoped {
        for ((parameter, _type), boundValue) <- matchedParameters.zip(scrutineeArguments) do
          environment.bind(parameter, boundValue)
        ifMatches
      }
    else
      otherwise
  }

  override def matchFailure(): R = ???

