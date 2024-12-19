package learner.utils.gpu

import com.aparapi.Kernel
import learner.utils.*

import scala.util.Random

object KernelRdMultMatrixParPut {
  var map = Map.empty[(Int, Int, Int), KernelRdMultMatrixParPut]

  def apply(batch: Int, n: Int, m: Int): KernelRdMultMatrixParPut = {
    if (map.keySet.contains((batch, n, m))) {
      map((batch, n, m))
    } else {
      val kernel = new KernelRdMultMatrixParPut(batch, n, m)
      map = map.updated((batch, n, m), kernel)
      kernel
    }
  }
}

class KernelRdMultMatrixParPut(val batch: Int, val n: Int, val m: Int) extends Kernel {
  var aa: Array[Double] = null
  var mat: Array[Double] = null
  var res: Array[Double] = null
  var param: Array[Double] = null
  var res2: Array[Double] = null
  this.setExplicit(true)

  override def run(): Unit = {
    val oh_raw = getGlobalId(0)
    val p = getGlobalId(1)

    if (oh_raw < n * m) {
      val oh = oh_raw
      var sum = 0d
      var k = 0
      while (k < m) {
        if (oh / n == k) {
          sum = sum + aa(p * n + (oh % n)) * mat(p * m + k)
        }
        k += 1
      }
      res(n * m * p + oh) = sum
    } else {
      val oh = oh_raw - n * m
      var sum = 0d
      var k = 0
      while (k < m) {
        sum = sum + param(n * m * p + k * m + oh) * mat(m * p + k)
        k += 1
      }
      res2(n * p + oh) = sum
    }
  }
}
