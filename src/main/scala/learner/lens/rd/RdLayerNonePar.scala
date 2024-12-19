package learner.lens.rd

//package learner.rd
//
//import com.aparapi.Kernel
//import learner.utils.gpu.KernelRdMultMatrixParPut
//import learner.utils.*
//import learner.utils.{given_toI_*, given_toI_+, given_toI_-, given_toI_N}
//
//import scala.util.Random
//
//case class RdLayerNonePar[B <: Int : toI, N <: Int : toI, M <: Int : toI]() extends ParaLens[M + (N * M), B * N, B * M] {
//  override def g(p: Reals[M + (N * M)], a: Reals[B * N]): Reals[B * M] = {
//    
//  }
//
//  override def p(p: Reals[M + (N * M)], a: Reals[B * N], b: Reals[B * M]): (Reals[M + (N * M)], Reals[B * N]) = {
//    
//  }
//}