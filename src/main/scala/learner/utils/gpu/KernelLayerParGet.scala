package learner.utils.gpu

import com.aparapi.Kernel

class KernelLayerParGet(batch: Int, n: Int, m: Int) extends Kernel {
  var res: Array[Double] = Array.ofDim[Double](batch * n)
  var param_matrix: Array[Double] = Array.ofDim[Double](n * m)
  var input_vec: Array[Double] = Array.ofDim[Double](batch * m)
  var param_vector: Array[Double] = Array.ofDim[Double](m)
  var mode: Array[Double] = null

  this.setExplicit(true)

  // mode(0) : None
  // mode(1) : ReLU
  // mode(2) : Tahn
  override def run(): Unit = {
    val h = getGlobalId(0)
    val p = getGlobalId(1)
    var sum = 0d
    var k = 0
    while (k < m) {
      sum = sum + param_matrix(h * m + k) * input_vec(p * m + k)
      k += 1
    }
    val affine = sum + param_vector(h)
    if (mode(0) == 0) {
      res(p * n + h) = sum
    } else if (mode(0) == 1) {
      res(p * n + h) = this.max(0, sum)
    } else {
      res(p * n + h) = this.tanh(sum)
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
