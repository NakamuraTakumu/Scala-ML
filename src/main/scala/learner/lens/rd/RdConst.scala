package learner.lens.rd

import learner.lens.Lens
import learner.utils.{Reals, given_toI_N, toI}

case class RdConst[N <: Int : toI](const: Reals[N]) extends Lens[0, N] {
  override def g(a: Reals[0]): Reals[N] = {
    const.clone_r
  }

  override def p(a: Reals[0], b: Reals[N]): Reals[0] = {
    Reals.empty
  }
}

object RdConst {
  def apply[N <: Int : toI](const: Double): RdConst[N] = RdConst(Reals.createSeq[N](_ => const))
}