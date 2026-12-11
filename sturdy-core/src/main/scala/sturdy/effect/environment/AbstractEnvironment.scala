package sturdy.effect.environment

import sturdy.data.{CombineFiniteKeyMap, JOptionA, JoinMap, MayJoin, WidenFiniteKeyMap}
import sturdy.values.{Combine, Finite, Join, MaybeChanged, Widen, Widening, finitely}


class AbstractEnvironment[Var, V](_init: Map[Var, V] = Map())(using Finite[Var], Join[V], Widen[V]) extends ClosableEnvironment[Var, V, Map[Var, V], MayJoin.WithJoin]:
  protected var env: Map[Var, V] = _init
  def getEnv: Map[Var, V] = env

  override def lookup(x: Var): JOptionA[V] =
    JOptionA(env.get(x))

  override def bind(x: Var, v: V): Unit = env = env + (x -> v)

  override def scoped[A](f: => A): A =
    val snapshot = env
    try f finally {
      env = snapshot
    }

  override def clear(): Unit =
    env = Map()

  override def closeEnvironment: Map[Var, V] = env
  override def loadClosedEnvironment(env: Map[Var, V]): Unit = this.env = env

  override type State = Map[Var, V]

  override def getState: Map[Var, V] = env
  override def setState(st: Map[Var, V]): Unit = env = st
  override def join: Join[Map[Var, V]] = implicitly
  override def widen: Widen[Map[Var, V]] = implicitly
