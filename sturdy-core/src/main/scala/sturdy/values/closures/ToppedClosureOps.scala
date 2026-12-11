package sturdy.values.closures

import sturdy.values.{Top, Topped}

given ToppedClosureOps[Vars, Body, Env, V]
                      (using ops:  ClosureOps[Vars, Body, Env, V, Closure[Vars, Body, Env]], top: Top[V])
                      : ClosureOps[Vars, Body, Env, V, Topped[Closure[Vars, Body, Env]]] with

  override def closureValue(params: Vars, body: Body, env: Env): Topped[Closure[Vars, Body, Env]] = Topped.Actual(Closure(None, params, body, env))
  override def recClosureValue(self: Vars, params: Vars, body: Body, env: Env): Topped[Closure[Vars, Body, Env]] = Topped.Actual(Closure(Some(self), params, body, env))
  override def invokeClosure(closure: Topped[Closure[Vars, Body, Env]])(invoke: (Option[Vars], Vars, Body, Env) => V): V = closure match {
    case Topped.Top => top.top
    case Topped.Actual(closure) => invoke(closure.self, closure.params, closure.body, closure.env)
  }

