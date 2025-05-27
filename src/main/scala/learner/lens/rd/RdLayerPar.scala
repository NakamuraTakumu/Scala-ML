package learner.lens.rd

import com.aparapi.Kernel
import learner.lens.ParaLens
import learner.utils.gpu.{Activation, KernelLayerParGet, KernelLayerParPut, KernelRdMultMatrixParPut}
import learner.utils.*
import learner.utils.given
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}

import scala.util.Random

case class RdLayerPar[B <: Int : toI, N <: Int : toI, M <: Int : toI](act : Activation) extends ParaLens[M + (N * M), B * N, B * M] {
  val batch = toI[B]
  val n = toI[N]
  val m = toI[M]

  override def action = (inputs : Reals[M + (N * M) + (B * N)]) => {
    val (params, inputvec) = inputs.split[M + (N * M),  (B * N)]
    val (paramvec, parammat) = params.split[M, N * M]
    val mode = act match
      case Activation.None => Array(0)
      case Activation.ReLU => Array(1)
      case Activation.Tanh => Array(2)
    val kernelGet = KernelLayerParGet(batch, n, m)
    kernelGet.param_vector = paramvec.array
    kernelGet.input_vec = inputvec.array
    kernelGet.param_matrix = parammat.array
    kernelGet.mode = mode
    kernelGet.res = Array.ofDim[Double](batch*m)
    kernelGet.res_affine = Array.ofDim[Double](batch * m)
    kernelGet.put(kernelGet.param_vector).put(kernelGet.input_vec).put(kernelGet.param_matrix).put(kernelGet.mode).put(kernelGet.res).put(kernelGet.res_affine)
    kernelGet.execute(com.aparapi.Range.create2D(m, batch))
    kernelGet.get(kernelGet.res).get(kernelGet.res_affine)
    val prediction = kernelGet.res.clone()
    val affine = kernelGet.res_affine.clone()

    (Reals(prediction*), new MorC[Bd[M + (N * M)+ B * N] :|: CUn, Bd[B * M] :|: CUn]{
      override def action = (answer : Reals[B*M]) =>{
        val kernelPut = KernelLayerParPut(batch, n, m)
        kernelPut.affined = affine
        kernelPut.mode = mode
        kernelPut.input_vec = inputvec.array
        kernelPut.param_vector = paramvec.array
        kernelPut.param_matrix = parammat.array
        kernelPut.grad_output_vec = answer.array

        kernelPut.grad_param_matrix = Array.ofDim[Double](batch * n * m)
        kernelPut.grad_param_vec = Array.ofDim[Double](batch * m)
        kernelPut.grad_input_vec = Array.ofDim[Double](batch * n)
        kernelPut.put(kernelPut.affined).put(kernelPut.mode).put(kernelPut.input_vec).put(kernelPut.param_vector)
          .put(kernelPut.param_matrix).put(kernelPut.grad_output_vec).put(kernelPut.grad_param_matrix).put(kernelPut.grad_param_vec)
          .put(kernelPut.grad_input_vec)
        kernelPut.execute(com.aparapi.Range.create2D(n * m + n, batch))
        kernelPut.get(kernelPut.grad_param_matrix).get(kernelPut.grad_param_vec).get(kernelPut.grad_input_vec)
        val gradParamMatrix = kernelPut.grad_param_matrix.clone()
        val gradParamVec = kernelPut.grad_param_vec.clone()
        val gradInputVec = Reals[B*N](kernelPut.grad_input_vec.clone()*)
  //      kernelPut.cleanUpArrays()
        val sumGradParamMatrix = Reals.create[N * M](i =>{
          var acc = 0.0
          for (j <- 0 until batch){
            acc = acc + gradParamMatrix(n * m * j + i)
          }
          (acc / batch)
        })


        val sumGradParamVec = Reals.create[M](i => {
          var acc = 0.0
          for (j <- 0 until batch) {
            acc = acc + gradParamVec(m * j + i)
          }
          (acc / batch)
        })

        sumGradParamVec ++ sumGradParamMatrix ++ gradInputVec
      }
    })
  }

//   override def runner: Reals[M + (N * M) + (B * N)]=> (Reals[B * M], Reals[B * M] => Reals[M + (N * M) + (B * N)]) = (inputs : Reals[M + (N * M) + (B * N)]) =>{
//     val (params, inputvec) = inputs.split[M + (N * M),  (B * N)]
//     val (paramvec, parammat) = params.split[M, N * M]
//     val mode = act match
//       case Activation.None => Array(0)
//       case Activation.ReLU => Array(1)
//       case Activation.Tanh => Array(2)
//     val kernelGet = KernelLayerParGet(batch, n, m)
//     kernelGet.param_vector = paramvec.array
//     kernelGet.input_vec = inputvec.array
//     kernelGet.param_matrix = parammat.array
//     kernelGet.mode = mode
//     kernelGet.res = Array.ofDim[Double](batch*m)
//     kernelGet.res_affine = Array.ofDim[Double](batch * m)
//     kernelGet.put(kernelGet.param_vector).put(kernelGet.input_vec).put(kernelGet.param_matrix).put(kernelGet.mode).put(kernelGet.res).put(kernelGet.res_affine)
//     kernelGet.execute(com.aparapi.Range.create2D(m, batch))
//     kernelGet.get(kernelGet.res).get(kernelGet.res_affine)
//     val prediction = kernelGet.res.clone()
//     val affine = kernelGet.res_affine.clone()
// //    println("--")
// //    println(prediction.mkString("Array(", ", ", ")"))
// //    println(affine.mkString("Array(", ", ", ")"))
// //    println("--")
// //    kernelGet.cleanUpArrays()
//     (Reals(prediction*), (answer : Reals[B*M]) => {
//       val kernelPut = KernelLayerParPut(batch, n, m)
//       kernelPut.affined = affine
//       kernelPut.mode = mode
//       kernelPut.input_vec = inputvec.array
//       kernelPut.param_vector = paramvec.array
//       kernelPut.param_matrix = parammat.array
//       kernelPut.grad_output_vec = answer.array

//       kernelPut.grad_param_matrix = Array.ofDim[Double](batch * n * m)
//       kernelPut.grad_param_vec = Array.ofDim[Double](batch * m)
//       kernelPut.grad_input_vec = Array.ofDim[Double](batch * n)
//       kernelPut.put(kernelPut.affined).put(kernelPut.mode).put(kernelPut.input_vec).put(kernelPut.param_vector)
//         .put(kernelPut.param_matrix).put(kernelPut.grad_output_vec).put(kernelPut.grad_param_matrix).put(kernelPut.grad_param_vec)
//         .put(kernelPut.grad_input_vec)
//       kernelPut.execute(com.aparapi.Range.create2D(n * m + n, batch))
//       kernelPut.get(kernelPut.grad_param_matrix).get(kernelPut.grad_param_vec).get(kernelPut.grad_input_vec)
//       val gradParamMatrix = kernelPut.grad_param_matrix.clone()
//       val gradParamVec = kernelPut.grad_param_vec.clone()
//       val gradInputVec = Reals[B*N](kernelPut.grad_input_vec.clone()*)
// //      kernelPut.cleanUpArrays()
//       val sumGradParamMatrix = Reals.create[N * M](i =>{
//         var acc = 0.0
//         for (j <- 0 until batch){
//           acc = acc + gradParamMatrix(n * m * j + i)
//         }
//         (acc / batch)
//       })


//       val sumGradParamVec = Reals.create[M](i => {
//         var acc = 0.0
//         for (j <- 0 until batch) {
//           acc = acc + gradParamVec(m * j + i)
//         }
//         (acc / batch)
//       })

//       sumGradParamVec ++ sumGradParamMatrix ++ gradInputVec
//     })
//   }
}