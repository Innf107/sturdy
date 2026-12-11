package sturdy.values.closures

import sturdy.effect.EffectStack
import sturdy.effect.failure.Failure
import sturdy.values.{Join, Powerset, Structural, Topped}
import sturdy.values.functions.FunctionOps

import scala.util.Random

trait ClosureOps[Vars, Body, Env, R, V] {
  def closureValue(params: Vars, body: Body, env: Env): V
  /** A recursive closure: `self` is bound to the closure itself when it is invoked. */
  def recClosureValue(self: Vars, params: Vars, body: Body, env: Env): V
  def invokeClosure(closure: V)(invoke: (Option[Vars], Vars, Body, Env) => R): R
}

case class Closure[Vars, Body, Env](self: Option[Vars], params: Vars, body: Body, env: Env)

given structuralClosure[Vars, Body, Env]
                       (using Structural[Vars], Structural[Body], Structural[Env]): Structural[Closure[Vars, Body, Env]] with {}

given ConcreteClosureOps[Vars, Body, Env, V]: ClosureOps[Vars, Body, Env, V, Closure[Vars, Body, Env]] with
  override def closureValue(params: Vars, body: Body, env: Env): Closure[Vars, Body, Env] = Closure(None, params, body, env)
  override def recClosureValue(self: Vars, params: Vars, body: Body, env: Env): Closure[Vars, Body, Env] = Closure(Some(self), params, body, env)
  override def invokeClosure(closure: Closure[Vars, Body, Env])(invoke: (Option[Vars], Vars, Body, Env) => V): V =
    invoke(closure.self, closure.params, closure.body, closure.env)