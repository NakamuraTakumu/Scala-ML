package learner.utils.gpu

import com.aparapi.Kernel

class KernelRdTanhPut(n: Int) extends Kernel {
  var a: Array[Double] = null
  var b: Array[Double] = null
  var res: Array[Double] = null

  this.setExplicit(true)

  override def run(): Unit = {
    val i = getGlobalId(0)
    res(i) = b(i) * (1 - this.pow(this.tanh(a(i)), 2))
  }
}

object KernelRdTanhPut {
  var map = Map.empty[Int, KernelRdTanhPut]

  def apply(n: Int): KernelRdTanhPut = {
    if (map.keySet.contains(n)) {
      map(n)
    } else {
      val kernel = new KernelRdTanhPut(n)
      map = map.updated(n, kernel)
      kernel
    }
  }
}