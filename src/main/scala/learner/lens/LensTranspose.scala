package learner.lens

import learner.lens.Lens
import learner.utils.*
import learner.utils.given

case class LensTranspose[N <: Int : toI, M <: Int : toI]() extends Lens[N * M, M * N] {
  override def g(a: Reals[N * M]): Reals[M * N] = a.transpose

  override def p(a: Reals[N * M], b: Reals[M * N]): Reals[N * M] = b.transpose
}
