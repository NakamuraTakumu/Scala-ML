package learner.utils.gpu

import com.aparapi.Kernel

class KernelCopy(n: Int) extends KernelBase {
  var a: Array[Double] = null
  var res: Array[Double] = null
  override def run(): Unit = {
    val i = getGlobalId(0)
    res(i) = a(i % n)
  }
}

object KernelCopy {
  var map = Map.empty[Int, KernelCopy]

  def apply(n: Int): KernelCopy = {
    if (map.keySet.contains(n)) {
      map(n)
    } else {
      val kernel = new KernelCopy(n)
      map = map.updated(n, kernel)
      kernel
    }
  }
}