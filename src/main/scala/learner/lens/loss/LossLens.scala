package learner.lens.loss

import learner.lens.Lens
import learner.utils.{Matrix, Reals, toI}

trait LossLens[N <: Int : toI] extends Lens[N, N] {
  def loss(a: Reals[N], b: Reals[N]): Double
}
