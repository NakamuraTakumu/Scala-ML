//package learner
//
//
//import learner.utils.*
//import learner.utils.{given_toI_+, given_toI_*, given_toI_-, given_toI_N}
//import scala.util.Random
//import scala.collection.parallel.CollectionConverters.*
//
//trait InitialPara[P <: Int, A <: Int, B <: Int](using toI[P], toI[A], toI[B]) extends ParaLens[P, A, B] {
//  type paramT = P
//  type inputT = A
//  type outputT = B
//
//  def generateParam(random: Random): Reals[P]
//
//  def prodWith[C <: Int, D <: Int, Q <: Int](lens: InitialPara[Q, C, D])(using toI[C], toI[D], toI[Q]): InitialPara[P + Q, A + C, B + D] = InitialParaMonProd(this,lens,true)
//
//  def prodWithSeq[C <: Int, D <: Int, Q <: Int](lens: InitialPara[Q, C, D])(using toI[C], toI[D], toI[Q]): InitialPara[P + Q, A + C, B + D] = InitialParaMonProd(this,lens,false)
//
//  def appendReparamI[Q <: Int : toI](l: InitialParaPropagateLens[Q, P]): InitialPara[Q, A, B] = InitialParaReparam(this,l)
//
//  def >>[Q <: Int, C <: Int](lbc: InitialPara[Q, B, C])(using toI[Q], toI[C]): InitialPara[Q + P, A, C] = InitialParaComp(this,lbc)
//
//  def parallel2[N <: Int](using toI[N]): InitialPara[N * P, N * A, N * B] = InitialParaParallel(this)
//}
//case class InitialParaComp[A <: Int : toI, B <: Int : toI, C <: Int : toI, P <: Int : toI, Q <: Int : toI](lab: InitialPara[P, A, B], lbc: InitialPara[Q, B, C]) extends InitialPara[Q + P, A, C] {
//  val original = ParaLensComp(lab, lbc)
//  override def g(qp: Reals[Q + P], a: Reals[A]): Reals[C] = original.g(qp,a)
//  override def p(qp: Reals[Q + P], a: Reals[A], c: Reals[C]): (Reals[Q + P], Reals[A]) = original.p(qp,a,c)
//  override def generateParam(random: Random): Reals[Q + P] = lbc.generateParam(random) ++ lab.generateParam(random)
//}
//
//case class InitialParaMonProd[A <: Int : toI, B <: Int : toI, C <: Int : toI, D <: Int : toI, P <: Int : toI, Q <: Int : toI](lab: InitialPara[P, A, B], lcd: InitialPara[Q, C, D], par: Boolean) extends InitialPara[P + Q, A + C, B + D] {
//  val original = ParaLensMonProd(lab,lcd,par)
//  override def generateParam(random: Random): Reals[P + Q] = lab.generateParam(random) ++ lcd.generateParam(random)
//  override def g(p: Reals[P + Q], a: Reals[A + C]): Reals[B + D] = original.g(p, a)
//  override def p(p: Reals[P + Q], a: Reals[A + C], b: Reals[B + D]): (Reals[P + Q], Reals[A + C]) = original.p(p, a, b)
//}
//
//case class InitialParaParallel[N <: Int : toI, P <: Int : toI, A <: Int : toI, B <: Int : toI](lab: InitialPara[P, A, B]) extends InitialPara[N * P, N * A, N * B] {
//  val pl = ParaLensParallel[N,P,A,B](lab)
//  override def generateParam(random: Random): Reals[N * P] = lab.generateParam(random).times[N]
//  override def g(p: Reals[N * P], a: Reals[N * A]): Reals[N * B] = pl.g(p, a)
//  override def p(p: Reals[N * P], a: Reals[N * A], b: Reals[N * B]): (Reals[N * P], Reals[N * A]) = pl.p(p, a, b)
//}
//
//case class InitialParaReparam[Q <: Int : toI, P <: Int : toI, A <: Int : toI, B <: Int : toI](lab: InitialPara[P, A, B], lens: InitialParaPropagateLens[Q, P]) extends InitialPara[Q, A, B] {
//  val reparam = ParaLensReparam(lab,lens)
//  override def generateParam(random: Random): Reals[Q] = lens.propagateInitialParam(lab.generateParam(random))
//  override def g(q: Reals[Q], a: Reals[A]): Reals[B] = reparam.g(q, a)
//  override def p(q: Reals[Q], a: Reals[A], b: Reals[B]): (Reals[Q], Reals[A]) = reparam.p(q, a, b)
//}
