package learner.utils

import scala.annotation.targetName
import scala.compiletime.ops.int.<=
import scala.language.implicitConversions
import scala.compiletime.ops.int.S

trait toI[N <: Int] {
  def v: Int
}

object toI {
  def apply[N <: Int](using n: toI[N]) = n.v

  type indT[F[_ <: Int]] = ForallInt[({type H[A <: Int] = F[A] => F[A + 1]})#H]

  def rec[N <: Int : toI, F[_ <: Int]](base: F[0], ind: indT[F]): F[N] = {
    toI[N] match {
      case 0 => base.asInstanceOf[F[N]]
      case _ => (ind.apply[N - 1].apply(rec[N - 1, F](base, ind))).asInstanceOf[F[N]]
    }
  }
}

given [N <: Int](using n: ValueOf[N]): toI[N] with
  def v = n.value

//given [N <: Int](using n: toI[N]): toI[S[N]] with
//  def v: Int = n.v + 1

given [N <: Int, M <: Int](using n: toI[N], m: toI[M]): toI[N + M] with
  def v: Int = n.v + m.v

given [N <: Int](using n: toI[N]): toI[--[N]] with
  def v: Int = -1 * n.v

given [N <: Int, M <: Int](using n: toI[N], m: toI[M]): toI[N * M] with
  def v: Int = n.v * m.v


//type +[A <: Int, B <: Int] = scala.compiletime.ops.int.+[A, B]
//type *[A <: Int, B <: Int] = scala.compiletime.ops.int.*[A, B]
//type -[A <: Int, B <: Int] = scala.compiletime.ops.int.-[A, B]
//type /[A <: Int, B <: Int] = scala.compiletime.ops.int./[A, B]

type +[A <: Int, B <: Int] <: Int
type *[A <: Int, B <: Int] <: Int
//type S[A <: Int] = scala.compiletime.ops.int.S[A]
type --[A <: Int] <: Int
type -[A <: Int, B <: Int] = A + --[B]
//type /[A <: Int, B <: Int] <: Int


