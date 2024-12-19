//package learner.utils.gpu
//
//import com.aparapi.Kernel
//
//class KernelLayerParPut(batch: Int, n: Int, m: Int) extends Kernel {
//  //var res: Array[Double] = Array.ofDim[Double](batch * n)
//  var param_matrix: Array[Double] = Array.ofDim[Double](n * m)
//  var input_vec: Array[Double] = Array.ofDim[Double](batch * m)
//  var param_vector: Array[Double] = Array.ofDim[Double](m)
//  var grad_output_vec: Array[Double] = Array.ofDim[Double](m)
//  var mode: Array[Double] = null
//  
//  var grad_param_matrix: Array[Double] = Array.ofDim[Double](n * m)
//  var grad_input_vec: Array[Double] = Array.ofDim[Double](n)
//  this.setExplicit(true)
//  // mode(0) : None
//  // mode(1) : ReLU
//  // mode(2) : Tahn
//  override def run(): Unit = {
//    val oh_raw = getGlobalId(0)
//    val p = getGlobalId(1)
//
//    if (oh_raw < n * m) {
//      val oh = oh_raw
//      var sum = 0d
//      var k = 0
//      while (k < m) {
//        if (oh / n == k) {
//          val grad = grad_output_vec(p * m + k)
//          if()
//          sum = sum + input_vec(p * n + (oh % n)) * grad_output_vec(p * m + k)
//        }
//        k += 1
//      }
//      grad_param_matrix(n * m * p + oh) = sum
//    } else {
//      val oh = oh_raw - n * m
//      var sum = 0d
//      var k = 0
//      while (k < m) {
//        sum = sum + param_matrix(n * m * p + k * m + oh) * grad_output_vec(m * p + k)
//        k += 1
//      }
//      grad_input_vec(n * p + oh) = sum
//    }
//  }
//}
//
//object KernelLayerParPut {
//  var map = Map.empty[(Int, Int, Int), KernelLayerParPut]
//
//  def apply(batch: Int, n: Int, m: Int): KernelLayerParPut = {
//    if (map.keySet.contains((batch, n, m))) {
//      map((batch, n, m))
//    } else {
//      val kernel = new KernelLayerParPut(batch, n, m)
//      map = map.updated((batch, n, m), kernel)
//      kernel
//    }
//  }
//}
