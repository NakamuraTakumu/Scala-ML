package learner.utils.gpu

import com.aparapi.Kernel

class KernelLayerParGet(batch: Int, n: Int, m: Int) extends KernelBase {
  var res: Array[Double] = Array.ofDim[Double](batch * m)
  var res_affine: Array[Double] = Array.ofDim[Double](batch * m)
  var param_matrix: Array[Double] = Array.ofDim[Double](n * m)
  var input_vec: Array[Double] = Array.ofDim[Double](batch * n)
  var param_vector: Array[Double] = Array.ofDim[Double](m)
  var mode: Array[Int] = null

  // mode(0) : None
  // mode(1) : ReLU
  // mode(2) : Tahn
  override def run(): Unit = {
    val h = getGlobalId(0)
    val p = getGlobalId(1)
    var sum = 0d
    var k = 0
    while (k < n) {
      sum = sum +
        param_matrix(h * n + k) *
          input_vec(p * n + k)
      k += 1
    }
    val affine = sum + param_vector(h)
    res_affine(p * m + h) = affine

    if (mode(0) == 0) {
      res(p * m + h) = affine
    } else if (mode(0) == 1) {
      res(p * m + h) = this.max(0, affine)
    } else {
      res(p * m + h) = this.tanh(affine)
    }
  }
}

object KernelLayerParGet {
  var map = Map.empty[(Int, Int, Int), KernelLayerParGet]

  def apply(batch: Int, n: Int, m: Int): KernelLayerParGet = {
    if (map.keySet.contains((batch, n, m))) {
      map((batch, n, m))
    } else {
      val kernel = new KernelLayerParGet(batch, n, m)
      map = map.updated((batch, n, m), kernel)
      kernel
    }
  }
}
