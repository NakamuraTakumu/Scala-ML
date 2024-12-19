package learner.utils

import learner.utils
import learner.utils.gpu.{KernelAddVec, KernelLayerParGet, KernelMultMatrixPar}
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}
import learner.utils.=>>>=.given
import learner.utils.=>>=.given
import learner.utils.=>=.given
import learner.utils.=%=.given
import java.lang.annotation.Annotation
import java.util.stream.IntStream

/*     m
  ( 0, 1, 2,
    3, 4, 5,
 n  6, 7, 8
    9, 10, 11)
 n=4
 m=3
 */

//32936
object Matrix {
  def cordToIndex[H <: Int, W <: Int](using toI[H], toI[W])(h: Int, w: Int): Int = {
    require(0 <= w && w < toI[W])
    require(0 <= h && h < toI[H])
    w + (h * toI[W])
  }

  def indexToCord[H <: Int, W <: Int](using toI[H], toI[W])(i: Int): (Int, Int) = {
    require(0 <= i && i < (toI[W] * toI[H]))
    (i / toI[W], i % toI[W])
  }

  def addVec[N <: Int : toI](a: Reals[N], b: Reals[N], a_sc: Double = 1, b_sc: Double = 1): Reals[N] = {
    val kernel = KernelAddVec(toI[N])
    kernel.a = a.array
    kernel.b = b.array
    kernel.res = Array.ofDim[Double](toI[N])
    kernel.a_sc = Array(a_sc)
    kernel.b_sc = Array(b_sc)
    kernel.put(kernel.a).put(kernel.b).put(kernel.res).put(kernel.b_sc).put(kernel.a_sc)
    kernel.execute(com.aparapi.Range.create(toI[N]))
    kernel.get(kernel.res)
    Reals(kernel.res.clone *)
  }

  def multPar[Batch <: Int : toI, N <: Int : toI, M <: Int : toI, L <: Int : toI](matrix1: Reals[Batch * N * M], matrix2: Reals[Batch * M * L]): Reals[Batch * N * L] = {
    val n = toI[N]
    val m = toI[M]
    val l = toI[L]
    val batch = toI[Batch]
    val kernel = KernelMultMatrixPar(batch, n, m, l)
    kernel.matrix1 = matrix1.array
    kernel.matrix2 = matrix2.array
    kernel.res = Array.ofDim[Double](batch * n * l)
    kernel.put(kernel.matrix1).put(kernel.matrix2).put(kernel.res)
    kernel.execute(com.aparapi.Range.create3D(n, l, batch))
    kernel.get(kernel.res)
    Reals(kernel.res.clone() *)
  }

  def applyvecPar[Batch <: Int : toI, H <: Int : toI, W <: Int : toI](matrix: Reals[Batch * H * W], vec: Reals[Batch * W]): Reals[Batch * H] = {
    Matrix.multPar[Batch, H, W, 1](matrix, vec.conversion).conversion
  }
}
