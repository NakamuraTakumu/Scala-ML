package learner.utils.gpu

import com.aparapi.Kernel

class KernelAdam(n: Int) extends Kernel {
  var tarray: Array[Double] = null
  var marray: Array[Double] = null
  var varray: Array[Double] = null
  var parray: Array[Double] = null
  var gradarray: Array[Double] = null
  var hyperparam: Array[Double] = null

  var resultt: Array[Double] = null
  var resultm: Array[Double] = null
  var resultv: Array[Double] = null
  var resultp: Array[Double] = null

  this.setExplicit(true)

  override def run(): Unit = {
    val lrm = hyperparam(0)
    val beta1m = hyperparam(1)
    val beta2m = hyperparam(2)
    val deltam = hyperparam(3)
    val i = getGlobalId(0)
    val ti = tarray(i) + 1
    resultt(i) = ti
    resultm(i) = beta1m * marray(i) + (1 - beta1m) * gradarray(i)
    resultv(i) = beta2m * varray(i) + (1 - beta2m) * gradarray(i) * gradarray(i)
    val m2 = resultm(i) / (1 - this.pow(beta1m, ti))
    val v2 = resultv(i) / (1 - this.pow(beta2m, ti))
    resultp(i) = parray(i) - lrm * (m2 / (this.sqrt(v2) + deltam))
  }
}

object KernelAdam {
  var map = Map.empty[Int, KernelAdam]

  def apply(n: Int): KernelAdam = {
    if (map.keySet.contains(n)) {
      map(n)
    } else {
      val kernel = new KernelAdam(n)
      map = map.updated(n, kernel)
      kernel
    }
  }
}