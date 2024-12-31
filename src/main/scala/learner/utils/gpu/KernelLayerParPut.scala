package learner.utils.gpu

import com.aparapi.Kernel

class KernelLayerParPut(batch: Int, n: Int, m: Int) extends KernelBase {
  //var res: Array[Double] = Array.ofDim[Double](batch * n)
  var param_matrix: Array[Double] = Array.ofDim[Double](n * m)
  var input_vec: Array[Double] = Array.ofDim[Double](batch * m)
  var param_vector: Array[Double] = Array.ofDim[Double](m)
  var grad_output_vec: Array[Double] = Array.ofDim[Double](batch * m)
  var affined: Array[Double] = Array.ofDim[Double](batch * m)

  var mode: Array[Int] = null

  var grad_param_matrix: Array[Double] = Array.ofDim[Double](batch * n * m)
  var grad_param_vec: Array[Double] = Array.ofDim[Double](batch * m)
  var grad_input_vec: Array[Double] = Array.ofDim[Double](batch * n)
  // mode(0) : None
  // mode(1) : ReLU
  // mode(2) : Tahn
  override def run(): Unit = {
    val oh_raw = getGlobalId(0)
    val p = getGlobalId(1)

    if (oh_raw < n * m) {
      val oh = oh_raw
      var sum = 0d
      var k = 0
      while (k < m) {
        if (oh / n == k) {

          var grad = 0.0
          if (mode(0) == 0){
            grad = grad_output_vec(p * m + k)
          }else if (mode(0) == 1){
            grad = if(affined(p * m + k) >= 0) grad_output_vec(p * m + k) else 0
          }else if (mode(0) == 2){
            grad = grad_output_vec(p * m + k) * (1 - this.pow(this.tanh(affined(p * m + k)), 2))
          }

          grad_param_vec(p * m + k) = grad
          sum = sum + input_vec(p * n + (oh % n)) * grad
        }
        k += 1
      }
      grad_param_matrix(n * m * p + oh) = sum
    } else {
      val oh = oh_raw - n * m
      var sum = 0d
      var k = 0
      while (k < m) {
//        sum = sum
//          + param_matrix(k * n + oh)
//          * grad_output_vec(m * p + k)
//        k += 1
        var grad = 0.0
        if (mode(0) == 0) {
          grad = grad_output_vec(p * m + k)
        } else if (mode(0) == 1) {
          grad = if (affined(p * m + k) >= 0) grad_output_vec(p * m + k) else 0
        } else if (mode(0) == 2) {
          grad = grad_output_vec(p * m + k) * (1 - this.pow(this.tanh(affined(p * m + k)), 2))
        }
        sum = sum
          + param_matrix(k * n + oh)
          * grad
        k += 1
      }

//      while (k < m) {
//        sum = sum + param(n * m * p + k * m + oh) * mat(m * p + k)
//        k += 1
//      }
//      res2(n * p + oh) = sum

      grad_input_vec(n * p + oh) = sum
    }
  }
}

object KernelLayerParPut {
  var map = Map.empty[(Int, Int, Int), KernelLayerParPut]

  def apply(batch: Int, n: Int, m: Int): KernelLayerParPut = {
    if (map.keySet.contains((batch, n, m))) {
      map((batch, n, m))
    } else {
      val kernel = new KernelLayerParPut(batch, n, m)
      map = map.updated((batch, n, m), kernel)
      kernel
    }
  }
}
