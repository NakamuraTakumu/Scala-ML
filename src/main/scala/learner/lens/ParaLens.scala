package learner.lens

import learner.lens.Lens
import learner.utils.*
import learner.utils.given
import learner.utils.MSLens.ActionT

trait ParaLens[P <: Int : toI, A <: Int : toI, B <: Int : toI] extends MSLens[Fd[P+A] <*> Bd[P+A], Fd[B] <*> Bd[B]] {
  type paramT = P
  type inputT = A
  type outputT = B

  def paramLength: Int = toI[P]

  def g(p: Reals[P], a: Reals[A]): Reals[B] = act.apply(p++a)._1

  def p(p: Reals[P], a: Reals[A], b: Reals[B]): (Reals[P], Reals[A]) = act.apply(p++a)._2.act.apply(b).split[P,A]

  def asMorC : MSLens[Fd[P+A] <*> Bd[P+A], Fd[B] <*> Bd[B]] = this

  def asLens : Lens[P+A, B] = {
    val msl: MSLens[Fd[P+A] <*> Bd[P+A], Fd[B] <*> Bd[B]] = asMorC
    new Lens[P+A, B] {
      override def act: ActionT[Fd[P + A] <*> Bd[P + A], Fd[B] <*> Bd[B]] = msl.act
    }
  }

  given paraLensConv[P <: Int : toI, A <: Int : toI, B <: Int : toI, P2 <: Int : toI, A2 <: Int : toI, B2 <: Int : toI](using P =%= P2, A =%= A2, B =%= B2)
  : Conversion[ParaLens[P, A, B], ParaLens[P2, A2, B2]] with
    def apply(l: ParaLens[P, A, B]): ParaLens[P2, A2, B2] = l.asInstanceOf[ParaLens[P2, A2, B2]]

  override def act: ActionT[Fd[P+A] <*> Bd[P+A], Fd[B] <*> Bd[B]] = (pa : Reals[P+A]) => {
    val (param, a) = pa.split[P,A]
    (g(param,a), new MSLens[Bd[P+A], Bd[B]] {
      override def act: ActionT[Bd[P+A], Bd[B]] = (b : Reals[B]) => {
        val (param2, a2) = p(param,a,b)
        param2 ++ a2
      }
    })
  }

  // def runner : ((Reals[P+A])) => (Reals[B], Reals[B] => (Reals[P+A])) = (pa : (Reals[P+A])) => {
  //   val (param,a) = pa.split[P,A]
  //   (g(param,a), (b : Reals[B]) => {
  //     val (p2, a2) = p(param, a, b)
  //     p2 ++ a2
  //   })
  // }

  def >>[Q <: Int : toI, C <: Int : toI](lbc: ParaLens[Q, B, C]): ParaLensComp[A, B, C, P, Q] = ParaLensComp(this, lbc)
  def >>[Q <: Int : toI, B2 <: Int : toI, C <: Int : toI](using B2 =%= B)(lbc: ParaLens[Q, B2, C]): ParaLensComp[A, B, C, P, Q] = ParaLensComp(this, lbc.conversion[Q,B,C])

  def <*>[C <: Int : toI, D <: Int : toI, Q <: Int : toI](lens: ParaLens[Q, C, D]) = ParaLensMonProd(this, lens)

  // def parallel[N <: Int : toI]: ParaLens[N * P, N * A, N * B] = ParaLensParallel(this)

  def appendReparam[Q <: Int : toI](l: Lens[Q, P]): ParaLens[Q, A, B] = ParaLensReparam(this, l)

  def conversion[P2 <: Int : toI, A2 <: Int : toI, B2 <: Int : toI](using P =%= P2, A =%= A2, B =%= B2): ParaLens[P2, A2, B2] = this
}

case class ParaLensComp[A <: Int : toI, B <: Int : toI, C <: Int : toI, P <: Int : toI, Q <: Int : toI](lab: ParaLens[P, A, B], lbc: ParaLens[Q, B, C]) extends ParaLens[Q + P, A, C] {
  override def act: ActionT[Fd[Q + P + A] <*> Bd[Q + P + A], Fd[C] <*> Bd[C]] = {
    val pre = LensId[Q]() <*> lab.asLens
    val comp = pre >> lbc.asLens
    comp.conversion.act
  }
}

case class ParaLensMonProd[A <: Int : toI, B <: Int : toI, C <: Int : toI, D <: Int : toI, P <: Int : toI, Q <: Int : toI](lab: ParaLens[P, A, B], lcd: ParaLens[Q, C, D]) extends ParaLens[P + Q, A + C, B + D] {
  override def act: ActionT[Fd[P + Q + (A + C)] <*> Bd[P + Q + (A + C)], Fd[B + D] <*> Bd[B + D]] = {
    val prod = lab.asLens <*> lcd.asLens
    val swapper = LensId[P]() <*> LensSwap[Q,A]() <*> LensId[C]()
    (swapper >> prod).conversion.act
  }
}

case class ParaLensReparam[Q <: Int : toI, P <: Int : toI, A <: Int : toI, B <: Int : toI](lab: ParaLens[P, A, B], lens: Lens[Q, P]) extends ParaLens[Q, A, B] {
  override def act : ActionT[Fd[Q + A] <*> Bd[Q + A], Fd[B] <*> Bd[B]] = {
    val pre = lens <*> LensId[A]()
    (pre >> lab).act
  }
}