package learner.lens

import learner.lens.Lens
import learner.utils.{Reals, toI}

import java.util.stream.IntStream

case class LensId[N <: Int : toI]() extends Lens[N, N] {
  override def g(a: Reals[N]): Reals[N] = a

  override def p(a: Reals[N], b: Reals[N]): Reals[N] = b
}