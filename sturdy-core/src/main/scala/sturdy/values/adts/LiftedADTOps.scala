package sturdy.values.adts

import sturdy.data.MayJoin
import sturdy.effect.environment.Environment
import sturdy.effect.failure.Failure


final class LiftedADTOps[Name, V, VADT, IADT](extract: VADT => IADT, inject: IADT => VADT)(using ops: ADTOps[Name, V, IADT])(using Failure) extends ADTOps[Name, V, VADT] {
  override def constructor(id: Name, args: Seq[V]): VADT = inject(ops.constructor(id, args))
  override def matches(scrutinee: VADT, cases: Seq[(Name, Seq[V] => V)]): V = ops.matches(extract(scrutinee), cases)

}

