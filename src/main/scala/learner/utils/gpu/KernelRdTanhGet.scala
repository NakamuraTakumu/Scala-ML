package learner.utils.gpu

import com.aparapi.Kernel

class KernelRdTanhGet(n: Int) extends Kernel {
  var a: Array[Double] = null
  var res: Array[Double] = null

  this.setExplicit(true)

  override def run(): Unit = {
    val i = getGlobalId(0)
    res(i) = this.tanh(a(i))
  }
}

object KernelRdTanhGet {
  var map = Map.empty[Int, KernelRdTanhGet]

  def apply(n: Int): KernelRdTanhGet = {
    if (map.keySet.contains(n)) {
      map(n)
    } else {
      val kernel = new KernelRdTanhGet(n)
      map = map.updated(n, kernel)
      kernel
    }
  }
}