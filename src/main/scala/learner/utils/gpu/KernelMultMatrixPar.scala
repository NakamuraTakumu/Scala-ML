package learner.utils.gpu

import com.aparapi.Kernel

class KernelMultMatrixPar(batch: Int, n: Int, m: Int, l: Int) extends Kernel {
  var res: Array[Double] = Array.ofDim[Double](batch * n * l)
  var matrix1: Array[Double] = Array.ofDim[Double](batch * n * m)
  var matrix2: Array[Double] = Array.ofDim[Double](batch * m * l)
  this.setExplicit(true)

  override def run(): Unit = {
    val oh = getGlobalId(0)
    val ow = getGlobalId(1)
    val p = getGlobalId(2)
    var sum = 0d
    var k = 0
    while (k < m) {
      sum = sum + matrix1(p * n * m + oh * m + k) * matrix2(p * m * l + k * l + ow)
      k += 1
    }
    res(p * n * l + ow + (oh * l)) = sum
  }
}

object KernelMultMatrixPar {
  var map = Map.empty[(Int, Int, Int, Int), KernelMultMatrixPar]

  def apply(batch: Int, n: Int, m: Int, l: Int): KernelMultMatrixPar = {
    if (map.keySet.contains((batch, n, m, l))) {
      map((batch, n, m, l))
    } else {
      val kernel = new KernelMultMatrixPar(batch, n, m, l)
      map = map.updated((batch, n, m, l), kernel)
      kernel
    }
  }
}
