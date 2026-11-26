package sturdy.values.adts

import sturdy.data.{MakeJoined, MayJoin, joinComputations}
import sturdy.effect.EffectStack
import sturdy.effect.environment.Environment
import sturdy.values.Top.top
import sturdy.values.{Join, Top, Topped}

final class ToppedADTConstructorOps[Name, V, VADTConstructor]
(using ops: ADTConstructorOps[Name, V, VADTConstructor]) extends ADTConstructorOps[Name, V, Topped[VADTConstructor]] {

  override def constructor(constructor: ADTConstructor[Name, V]): Topped[VADTConstructor] =
    Topped.Actual(ops.constructor(constructor))
}

final class ToppedADTMatching[Name, V, VType, VADTConstructor, R]
(using ops: ADTMatching[Name, V, VType, VADTConstructor, R], typedTop: TypedTop[VType, V])
(using EffectStack, Join[R]) extends ADTMatching[Name, V, VType, Topped[VADTConstructor], R] {

  override def matches[J[_] <: MayJoin[_]](scrutinee: Topped[VADTConstructor],
                                           matchedName: Name,
                                           matchedParameters: Seq[(Name, VType)],
                                           environment: Environment[Name, V, J],
                                           ifMatches: => R,
                                           otherwise: => R): R =
    scrutinee match
      case Topped.Actual(actualScrutinee) =>
        ops.matches(actualScrutinee, matchedName, matchedParameters, environment, ifMatches, otherwise)
      case Topped.Top =>
        def evalMatchingBranch() = environment.scoped {
          for (parameter, parameterType) <- matchedParameters do {
            environment.bind(parameter, typedTop(parameterType))
          }
          ifMatches
        }

        joinComputations(evalMatchingBranch())(otherwise)

  override def matchFailure(): R = ???
}

