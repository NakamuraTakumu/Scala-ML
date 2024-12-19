package learner.utils

import learner.lens.{ParaLens, ParaLensComp, ParaLensMonProd, ParaLensObv}
import learner.lens.rd.{RdMultMatrixPar, RdVecAdd}

import scala.annotation.targetName
import scala.util.Random

trait WithParamGen[P <: Int : toI, N <: Int : toI, M <: Int : toI, PL <: ParaLens[P, N, M]] {
  def generateInitialParam(rnd: Random): Reals[P]
}

object WithParamGen {
  def comp[P <: Int : toI, Q <: Int : toI, N <: Int : toI, M <: Int : toI, L <: Int : toI, PL1 <: ParaLens[P, N, M], PL2 <: ParaLens[Q, M, L]]
  (l1: WithParamGen[P, N, M, PL1], l2: WithParamGen[Q, M, L, PL2]): WithParamGen[Q + P, N, L, ParaLensComp[N, M, L, P, Q]] = new WithParamGen[Q + P, N, L, ParaLensComp[N, M, L, P, Q]] {
    override def generateInitialParam(rnd: Random): Reals[Q + P] = l2.generateInitialParam(rnd) ++ l1.generateInitialParam(rnd)
  }

  def monProd[P <: Int : toI, Q <: Int : toI, N <: Int : toI, M <: Int : toI, L <: Int : toI, R <: Int : toI, PL1 <: ParaLens[P, N, M], PL2 <: ParaLens[Q, L, R]]
  (l1: WithParamGen[P, N, M, PL1], l2: WithParamGen[Q, L, R, PL2]): WithParamGen[P + Q, N + L, M + R, ParaLensMonProd[N, M, L, R, P, Q]] = new WithParamGen[P + Q, N + L, M + R, ParaLensMonProd[N, M, L, R, P, Q]] {
    override def generateInitialParam(rnd: Random): Reals[P + Q] = l1.generateInitialParam(rnd) ++ l2.generateInitialParam(rnd)
  }

  given withparagen_mmp[N <: Int : toI, M <: Int : toI, B <: Int : toI]: WithParamGen[B * (N * M), B * N, B * M, RdMultMatrixPar[B, N, M]] with
    override def generateInitialParam(rnd: Random): Reals[B * (N * M)] = Reals[B * (N * M)](Array.fill(toI[B] * toI[N] * toI[M])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *)

  given withparagen_av[N <: Int : toI]: WithParamGen[N, N, N, RdVecAdd[N]] with
    override def generateInitialParam(rnd: Random): Reals[N] = Reals[N](Array.fill(toI[N])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *)

  given withparagen_p0[N <: Int : toI, M <: Int : toI]: WithParamGen[0, N, M, ParaLensObv[N, M]] with
    override def generateInitialParam(rnd: Random): Reals[0] = Reals.empty
}

//given[P <: Int : toI,Q <: Int : toI, N <: Int : toI, M <: Int : toI,L <: Int : toI, PL1 <: ParaLens[P,N,M], PL2 <: ParaLens[Q,M,L]]
//  (using l1 : WithParamGen[P,N,M,PL1], l2 : WithParamGen[Q,M,L,PL2]) : WithParamGen[Q+P,N,L,ParaLensComp] with
//  override def generateInitialParam(rnd: Random): Reals[Q + P] = l2.generateInitialParam(rnd) ++ l1.generateInitialParam(rnd)

