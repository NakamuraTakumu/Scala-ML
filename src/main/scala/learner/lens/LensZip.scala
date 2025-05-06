package learner.lens

import learner.lens.Lens
import learner.utils.*
import learner.utils.given

import learner.utils.{given_toI_*, given_toI_+, given_toI_N}

case class LensZip[B <: Int : toI, N <: Int : toI, M <: Int : toI]() extends Lens[B * N + B * M, B * (N + M)] {
  override def g(a: Reals[B * N + (B * M)]): Reals[B * (N + M)] = a.zip[N, M, B]

  override def p(a: Reals[B * N + (B * M)], b: Reals[B * (N + M)]): Reals[B * N + (B * M)] = b.unzip[N, M, B]
}
