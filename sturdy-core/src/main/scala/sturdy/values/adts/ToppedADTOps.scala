//package sturdy.values.adts
//
//import sturdy.data.{MakeJoined, MayJoin, joinComputations, joinWithFailure}
//import sturdy.effect.EffectStack
//import sturdy.effect.environment.Environment
//import sturdy.effect.failure.Failure
//import sturdy.util.Lazy
//import sturdy.values.MaybeChanged.{Changed, Unchanged}
//import sturdy.values.Top.top
//import sturdy.values.Topped.Actual
//import sturdy.values.{Combine, Join, MaybeChanged, Top, Topped, Widen, Widening}
//
//final class ToppedADTConstructorOps[Name, V, VADTConstructor]
//(using ops: ADTConstructorOps[Name, V, VADTConstructor]) extends ADTConstructorOps[Name, V, Topped[VADTConstructor]] {
//
//  override def constructor(constructor: ADTConstructor[Name, V]): Topped[VADTConstructor] =
//    Topped.Actual(ops.constructor(constructor))
//}
//
//final class ToppedADTMatching[Name, V, VType, VADTConstructor, R]
//(using ops: ADTMatching[Name, V, VType, VADTConstructor, R], typedTop: TypedTop[VType, V], failure: Failure)
//(using EffectStack, Join[R]) extends ADTMatching[Name, V, VType, Topped[VADTConstructor], R] {
//
//  override def matches[J[_] <: MayJoin[_]](scrutinee: Topped[VADTConstructor],
//                                           matchedName: Name,
//                                           matchedParameters: Seq[(Name, VType)],
//                                           environment: Environment[Name, V, J],
//                                           ifMatches: => R,
//                                           otherwise: => R): R =
//    scrutinee match
//      case Topped.Actual(actualScrutinee) =>
//        ops.matches(actualScrutinee, matchedName, matchedParameters, environment, ifMatches, otherwise)
//      case Topped.Top =>
//        def evalMatchingBranch() = environment.scoped {
//          for (parameter, parameterType) <- matchedParameters do {
//            environment.bind(parameter, typedTop(parameterType))
//          }
//          ifMatches
//        }
//
//        joinComputations(evalMatchingBranch())(otherwise)
//
//  override def matchFailure(): R = failure(MatchFailure, "")
//}
//
//given JoinToppedADTConstructor[Name, V](using join: Lazy[Join[V]]) : Join[Topped[ADTConstructor[Name, V]]] with
//  def apply(toppedConstructor1: Topped[ADTConstructor[Name, V]], toppedConstructor2: Topped[ADTConstructor[Name, V]]): MaybeChanged[Topped[ADTConstructor[Name, V]]] = {
//    (toppedConstructor1, toppedConstructor2) match
//      case (Actual(constructor1), Actual(constructor2)) if constructor1.name == constructor2.name =>
//        val name = constructor1.name
//        val maybeChangedArguments = constructor1.arguments.zip(constructor2.arguments).map(join.force.apply)
//        val hasChanged = maybeChangedArguments.exists(_.hasChanged)
//        val arguments = maybeChangedArguments.map(_.get)
//        if hasChanged then
//          Changed(Actual(ADTConstructor(name, arguments)))
//        else
//          Unchanged(Actual(ADTConstructor(name, arguments)))
//      case (Topped.Top, Topped.Top) => Unchanged(Topped.Top)
//      case _ => Changed(Topped.Top)
//  }
//
//// TODO: this is probably too aggressive
//given WidenToppedADTConstructor[Name, V](using Lazy[Widen[V]]) : Widen[Topped[ADTConstructor[Name, V]]] with
//  def apply(toppedConstructor1: Topped[ADTConstructor[Name, V]], toppedConstructor2: Topped[ADTConstructor[Name, V]]): MaybeChanged[Topped[ADTConstructor[Name, V]]] = {
//    (toppedConstructor1, toppedConstructor2) match
//      case (Topped.Top, Topped.Top) => Unchanged(Topped.Top)
//      case _ => Changed(Topped.Top)
//  }
