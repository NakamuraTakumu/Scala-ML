package learner.lens.rd

import learner.lens.Lens
import learner.utils.gpu.KernelRdReLUGet
import learner.utils.{Matrix, Reals, toI}

//case class RdReLU[N <: Int : toI]() extends Lens[N, N] {
//  def apply[N <: Int : toI]: RdReLU[N] = RdReLU()
//
//  override def g(a: Reals[N]): Reals[N] = {
//      val aarray = a.array
//      val result = new Array[Double](toI[N])
//      val runner = new com.aparapi.Kernel {
//        def run(): Unit = {
//          val i = getGlobalId(0)
//          result(i) = this.max(0, aarray(i))
//        }
//      }
//      runner.execute(com.aparapi.Range.create(toI[N]))
//      runner.dispose()
//      Reals(result *)
//  }
//
//  override def p(a: Reals[N], b: Reals[N]): Reals[N] = {
//      val aarray = a.array
//      val barray = b.array
//
//      val result = new Array[Double](toI[N])
//      val runner = new com.aparapi.Kernel {
//        def run(): Unit = {
//          val i = getGlobalId(0)
//          result(i) = if (aarray(i) >= 0) barray(i) else 0
//        }
//      }
//      runner.execute(com.aparapi.Range.create(toI[N]))
//      runner.dispose()
//      Reals(result *)
//  }
//}
case class RdReLU[N <: Int : toI]() extends Lens[N, N] {
  def apply[N <: Int : toI]: RdReLU[N] = RdReLU()

  override def g(a: Reals[N]): Reals[N] = {
    val kernel = KernelRdReLUGet(toI[N])
    kernel.a = a.array
    kernel.b = a.array
    kernel.res = Array.ofDim[Double](toI[N])
    kernel.put(kernel.a).put(kernel.b).put(kernel.res)
    kernel.execute(com.aparapi.Range.create(toI[N]))
    kernel.get(kernel.res)
    Reals(kernel.res.clone() *)
  }

  override def p(a: Reals[N], b: Reals[N]): Reals[N] = {
    val kernel = KernelRdReLUGet(toI[N])
    kernel.a = a.array
    kernel.b = b.array
    kernel.res = Array.ofDim[Double](toI[N])
    kernel.put(kernel.a).put(kernel.b).put(kernel.res)
    kernel.execute(com.aparapi.Range.create(toI[N]))
    kernel.get(kernel.res)
    Reals(kernel.res.clone() *)
  }
}