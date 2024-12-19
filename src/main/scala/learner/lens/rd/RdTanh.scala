package learner.lens.rd

import learner.lens.Lens
import learner.utils.gpu.{KernelRdTanhGet, KernelRdTanhPut}
import learner.utils.{Matrix, Reals, toI}

case class RdTanh[N <: Int : toI]() extends Lens[N, N] {
  def apply[N <: Int : toI]: RdTanh[N] = RdTanh()

  override def g(a: Reals[N]): Reals[N] = {
    val kernel = KernelRdTanhGet(toI[N])
    kernel.a = a.array
    kernel.res = new Array[Double](toI[N])
    kernel.put(kernel.a).put(kernel.res)
    kernel.execute(com.aparapi.Range.create(toI[N]))
    kernel.get(kernel.res)
    Reals(kernel.res.clone() *)
  }

  override def p(a: Reals[N], b: Reals[N]): Reals[N] = {
    val kernel = KernelRdTanhPut(toI[N])
    kernel.a = a.array
    kernel.b = b.array
    kernel.res = new Array[Double](toI[N])
    kernel.put(kernel.a).put(kernel.b).put(kernel.res)
    kernel.execute(com.aparapi.Range.create(toI[N]))
    kernel.get(kernel.res)
    Reals(kernel.res.clone() *)
  }
}
