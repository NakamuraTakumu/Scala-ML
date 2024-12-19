package learner.utils.gpu

import com.aparapi.Kernel

class KernelQuadraticError(n: Int) extends Kernel {
  var a: Array[Double] = null
  var b: Array[Double] = null
  var res: Array[Double] = null

  this.setExplicit(true)

  override def run(): Unit = {
    val i = getGlobalId(0)
    res(i) = this.pow(a(i) - b(i), 2)
  }
}

object KernelQuadraticError {
  var map = Map.empty[Int, KernelQuadraticError]

  def apply(n: Int): KernelQuadraticError = {
    if (map.keySet.contains(n)) {
      map(n)
    } else {
      val kernel = new KernelQuadraticError(n)
      map = map.updated(n, kernel)
      kernel
    }
  }
}