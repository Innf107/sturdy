package sturdy.values.closures

import sturdy.effect.EffectStack
import sturdy.values.{Join, Powerset}

given PowersetClosureOps[Vars, Body, Env, R]
                        (using ops: ClosureOps[Vars, Body, Env, R, Closure[Vars, Body, Env]])
                        (using EffectStack, Join[R]): ClosureOps[Vars, Body, Env, R, Powerset[Closure[Vars, Body, Env]]] with

  override def closureValue(params: Vars, body: Body, env: Env): Powerset[Closure[Vars, Body, Env]] =
    Powerset(ops.closureValue(params, body, env))
  
  override def recClosureValue(self: Vars, params: Vars, body: Body, env: Env): Powerset[Closure[Vars, Body, Env]] =
    Powerset(ops.recClosureValue(self, params, body, env))
  
  override def invokeClosure(closure: Powerset[Closure[Vars, Body, Env]])
                            (invoke: (Option[Vars], Vars, Body, Env) => R): R =
    closure.foldJoin(c => invoke(c.self, c.params, c.body, c.env))