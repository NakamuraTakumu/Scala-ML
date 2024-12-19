package learner.lens.rd

import com.aparapi.Kernel
import learner.lens.ParaLens
import learner.utils.*
import learner.utils.gpu.KernelRdMultMatrixParPut
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}

import scala.util.Random

case class RdMultMatrixPar[B <: Int : toI, N <: Int : toI, M <: Int : toI]() extends ParaLens[B * (N * M), B * N, B * M] {
  val batch = toI[B]
  val n = toI[N]
  val m = toI[M]

  override def g(p: Reals[B * (N * M)], a: Reals[B * N]): Reals[B * M] = {
    Matrix.applyvecPar(p.asInstanceOf[Reals[B * M * N]], a)
  }

  override def p(p: Reals[B * (N * M)], a: Reals[B * N], b: Reals[B * M]): (Reals[B * (N * M)], Reals[B * N]) = {
    val kernel = KernelRdMultMatrixParPut(batch, n, m)
    kernel.aa = a.array
    kernel.mat = b.array
    kernel.res = Array.ofDim[Double](batch * n * m)
    kernel.param = p.array
    kernel.res2 = Array.ofDim[Double](batch * n)
    kernel.put(kernel.aa).put(kernel.mat).put(kernel.res).put(kernel.param).put(kernel.res2)
    kernel.setExecutionMode(Kernel.EXECUTION_MODE.AUTO)
    kernel.execute(com.aparapi.Range.create2D(n * m + n, batch))
    kernel.get(kernel.res).get(kernel.res2)

    //runner2.dispose()
    val outP = Reals[B * (N * M)](kernel.res.clone() *)
    val outA = Reals[B * N](kernel.res2.clone() *)
    (outP, outA)
  }
}