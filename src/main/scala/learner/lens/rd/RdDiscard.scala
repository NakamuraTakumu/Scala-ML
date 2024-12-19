package learner.lens.rd

import learner.lens.Lens
import learner.utils.{Reals, given_toI_N, toI}

case class RdDiscard[N <: Int : toI]() extends Lens[N, 0] {
  def apply[N <: Int : toI]: RdDiscard[N] = RdDiscard()

  override def g(a: Reals[N]): Reals[0] = {
    Reals.empty
  }

  override def p(a: Reals[N], b: Reals[0]): Reals[N] = {
    Reals.createSeq(_ => 0)
  }
}