package learner.lens

import learner.lens.Lens
import learner.utils.*
import learner.utils.given

import learner.utils.{given_toI_*, given_toI_+, given_toI_N}

case class LensUnzip[B <: Int : toI, N <: Int : toI, M <: Int : toI]() extends Lens[B * (N + M), (B * N) + (B * M)] {
  override def g(a: Reals[B * (N + M)]): Reals[(B * N) + (B * M)] = a.unzip[N, M, B]

  override def p(a: Reals[B * (N + M)], b: Reals[(B * N) + (B * M)]): Reals[B * (N + M)] = b.zip[N, M, B]
}
