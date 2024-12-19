package learner.utils.gpu

import com.aparapi.Kernel

class KernelRdReLUGet(n: Int) extends Kernel {
  var a: Array[Double] = null
  var b: Array[Double] = null
  var res: Array[Double] = null
  this.setExplicit(true)

  override def run(): Unit = {
    val i = getGlobalId(0)
    res(i) = if (a(i) >= 0) b(i) else 0
  }
}

object KernelRdReLUGet {
  var map = Map.empty[Int, KernelRdReLUGet]

  def apply(n: Int): KernelRdReLUGet = {
    if (map.keySet.contains(n)) {
      map(n)
    } else {
      val kernel = new KernelRdReLUGet(n)
      map = map.updated(n, kernel)
      kernel
    }
  }
}