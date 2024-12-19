package learner.utils.gpu

import com.aparapi.Kernel

class KernelAddVec(n: Int) extends Kernel {
  var a: Array[Double] = null
  var b: Array[Double] = null
  var a_sc: Array[Double] = null
  var b_sc: Array[Double] = null
  var res: Array[Double] = null

  this.setExplicit(true)

  override def run(): Unit = {
    val i = getGlobalId(0)
    res(i) = a_sc(0) * a(i) + b_sc(0) * b(i)
  }
}

object KernelAddVec {
  var map = Map.empty[Int, KernelAddVec]

  def apply(n: Int): KernelAddVec = {
    if (map.keySet.contains(n)) {
      map(n)
    } else {
      val kernel = new KernelAddVec(n)
      map = map.updated(n, kernel)
      kernel
    }
  }
}