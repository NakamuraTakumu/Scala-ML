package learner.lens.loss

import learner.lens.Lens
import learner.utils.gpu.KernelQuadraticError
import learner.utils.{Matrix, Reals, toI}

case class QuadraticError[N <: Int : toI]() extends LossLens[N] {
  override def g(a: Reals[N]): Reals[N] = a

  override def p(a: Reals[N], b: Reals[N]): Reals[N] = {
    Matrix.addVec(a, b, 1, -1)
  }

  override def loss(a: Reals[N], b: Reals[N]): Double = {
    val kernel = KernelQuadraticError(toI[N])
    kernel.a = a.array
    kernel.b = b.array
    kernel.res = Array.ofDim[Double](toI[N])
    kernel.put(kernel.a).put(kernel.b).put(kernel.res)
    kernel.execute(com.aparapi.Range.create(toI[N]))
    kernel.get(kernel.res)
    val res2 = kernel.res.clone
    var acc = 0d
    for (i <- 0 until toI[N]) {
      acc = acc + res2(i)
    }
    acc / 2
  }
}
