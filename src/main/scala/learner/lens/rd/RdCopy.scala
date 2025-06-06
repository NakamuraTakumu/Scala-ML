package learner.lens.rd

import learner.InitialParaPropagateLens
import learner.utils.*
import learner.utils.given

import learner.utils.gpu.KernelCopy
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}


case class RdCopy[N <: Int : toI, M <: Int : toI](val averaging: Boolean) extends InitialParaPropagateLens[N, M * N] {
  val n = toI[N]
  val m = toI[M]

  override def g(a: Reals[N]): Reals[M * N] = {
    //a.times[M]
    val kernel = KernelCopy(toI[N])
    kernel.a = a.array
    kernel.res = Array.ofDim[Double](m * n)
    kernel.put(kernel.a).put(kernel.res)
    kernel.execute(com.aparapi.Range.create(m * n))
    kernel.get(kernel.res)
    Reals(kernel.res.clone *)
  }

  override def p(a: Reals[N], b: Reals[M * N]): Reals[N] = {
    var output = Reals.create[N](_ => 0.0)
    val bs = b.divide[M, N]
    bs.array.foreach(i => {
      output = output.map2(i, x => y => x + y)
    })
    if (averaging) {
      output = output.map(x => x / toI[M].toDouble)
    }
    output
  }

  override def propagateInitialParam(b: Reals[M * N]): Reals[N] = b.take[N]
}

object RdCopy {
  def apply[N <: Int : toI, M <: Int : toI]: RdCopy[N, M] = RdCopy[N, M](false)
}