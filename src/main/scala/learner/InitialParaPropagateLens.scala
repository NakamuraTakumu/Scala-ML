package learner

import learner.lens.Lens
import learner.utils.*
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}

import scala.util.Random

trait InitialParaPropagateLens[A <: Int, B <: Int](using toI[A], toI[B]) extends Lens[A, B] {
  def propagateInitialParam(b: Reals[B]): Reals[A]

  def >>[C <: Int](lbc: InitialParaPropagateLens[B, C])(using toI[C]): InitialParaPropagateLens[A, C] = {
    val lab = this;
    val superlen = this.>>(lbc)
    new InitialParaPropagateLens[A, C] {
      override def g(a: Reals[A]): Reals[C] = superlen.g(a)

      override def p(a: Reals[A], c: Reals[C]): Reals[A] = superlen.p(a, c)

      override def propagateInitialParam(b: Reals[C]): Reals[A] = lab.propagateInitialParam(lbc.propagateInitialParam(b))
    }
  }

  def prodWith[C <: Int, D <: Int](lens: InitialParaPropagateLens[C, D])(using toI[C], toI[D]): InitialParaPropagateLens[A + C, B + D] = {
    val lab = this
    val superlen = this.prodWith(lens)
    new InitialParaPropagateLens[A + C, B + D] {
      override def g(a: Reals[A + C]): Reals[B + D] = superlen.g(a)

      override def p(a: Reals[A + C], b: Reals[B + D]): Reals[A + C] = superlen.p(a, b)

      override def propagateInitialParam(b: Reals[B + D]): Reals[A + C] = lab.propagateInitialParam(b.take[B]) ++ lens.propagateInitialParam(b.takeRight[D])
    }
  }
}
