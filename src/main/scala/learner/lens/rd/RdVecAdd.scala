package learner.lens.rd

import learner.lens.ParaLens
import learner.utils.{Matrix, Reals, toI}

import scala.util.Random

case class RdVecAdd[N <: Int : toI]() extends ParaLens[N, N, N] {
  def apply[N <: Int : toI]: RdVecAdd[N] = RdVecAdd()

  override def g(p: Reals[N], a: Reals[N]): Reals[N] = {
    Matrix.addVec(p, a)
  }

  override def p(p: Reals[N], a: Reals[N], b: Reals[N]): (Reals[N], Reals[N]) = (b, b)
}
