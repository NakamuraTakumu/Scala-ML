package learner.lens

import learner.lens.Lens
import learner.utils.*
import learner.utils.given
import learner.utils.MorC.actionT

trait ParaLens[P <: Int : toI, A <: Int : toI, B <: Int : toI] extends MorC[Fd[P+A] :|: Bd[P+A] :|: CUn, Fd[B] :|: Bd[B] :|: CUn] {
  type paramT = P
  type inputT = A
  type outputT = B

  def paramLength: Int = toI[P]

  def g(p: Reals[P], a: Reals[A]): Reals[B] = action.apply(p++a)._1

  def p(p: Reals[P], a: Reals[A], b: Reals[B]): (Reals[P], Reals[A]) = action.apply(p++a)._2.action.apply(b).split[P,A]

  def asMorC : MorC[Fd[P+A] :|: Bd[P+A] :|: CUn, Fd[B] :|: Bd[B] :|: CUn] = this

  def asLens : Lens[P+A, B] = {
    val morc = asMorC
    new Lens[P+A, B] {
      override def action: actionT[Fd[P + A] :|: Bd[P + A] :|: CUn, Fd[B] :|: Bd[B] :|: CUn] = morc.action
    }
  }

  override def action: actionT[Fd[P + A] :|: Bd[P + A] :|: CUn, Fd[B] :|: Bd[B] :|: CUn] = (pa : Reals[P+A]) => {
    val (param, a) = pa.split[P,A]
    (g(param,a), new MorC[Bd[P+A] :|: CUn, Bd[B] :|: CUn] {
      override def action: actionT[Bd[P+A] :|: CUn, Bd[B] :|: CUn] = (b : Reals[B]) => {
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
  override def action: actionT[Fd[Q + P + A] :|: Bd[Q + P + A] :|: CUn, Fd[C] :|: Bd[C] :|: CUn] = {
    val pre = LensId[Q]() <*> lab.asLens
    val comp = pre >> lbc.asLens
    comp.conversion.action
  }
}

case class ParaLensMonProd[A <: Int : toI, B <: Int : toI, C <: Int : toI, D <: Int : toI, P <: Int : toI, Q <: Int : toI](lab: ParaLens[P, A, B], lcd: ParaLens[Q, C, D]) extends ParaLens[P + Q, A + C, B + D] {
  override def action: actionT[Fd[P + Q + (A + C)] :|: Bd[P + Q + (A + C)] :|: CUn, Fd[B + D] :|: Bd[B + D] :|: CUn] = {
    val prod = lab.asLens <*> lcd.asLens
    val swapper = LensId[P]() <*> LensSwap[Q,A]() <*> LensId[C]()
    (swapper >> prod).conversion.action
  }
}

// case class ParaLensParallel[N <: Int : toI, P <: Int : toI, A <: Int : toI, B <: Int : toI](lab: ParaLens[P, A, B]) extends ParaLens[N * P, N * A, N * B] {
//   override def runner: ((Reals[N * P + N * A])) => (Reals[N * B], Reals[N * B] => (Reals[N * P + N * A])) = (npna:(Reals[N * P + N * A])) => {
//     val (np, na) = npna.split[N*P, N*A]
//     val ps = np.divide[N,P]
//     val as = na.divide[N,A]
//     val bs_raw = Array.ofDim[Reals[B]](toI[N])
//     val bs_runner_raw = Array.ofDim[Reals[B] => (Reals[P+A])](toI[N])
//     Range(0, toI[N]).foreach(i => {
//       val (b, runnerb) = lab.runner(ps(i) ++ as(i))
//       bs_raw(i) = b
//       bs_runner_raw(i) = runnerb
//     })
//     val bs = SizedArray[N, Reals[B]](bs_raw*).flatten[B, Double]
//     (bs, (nb: Reals[N*B]) => {
//       val bs2 = nb.divide[N,B]
//       val ps2_raw = Array.ofDim[Reals[P]](toI[N])
//       val as2_raw = Array.ofDim[Reals[A]](toI[N])
//       Range(0, toI[N]).foreach(i => {
//         val (ps2, as2) = bs_runner_raw(i)(bs2(i)).split[P,A]
//         ps2_raw(i) = ps2
//         as2_raw(i) = as2
//       })
//       val ps2 = SizedArray[N,Reals[P]](ps2_raw*).flatten[P, Double]
//       val as2 = SizedArray[N,Reals[A]](as2_raw*).flatten[A, Double]
//       ps2++ as2
//     })
//   }
// }

case class ParaLensReparam[Q <: Int : toI, P <: Int : toI, A <: Int : toI, B <: Int : toI](lab: ParaLens[P, A, B], lens: Lens[Q, P]) extends ParaLens[Q, A, B] {
  override def action : actionT[Fd[Q + A] :|: Bd[Q + A] :|: CUn, Fd[B] :|: Bd[B] :|: CUn] = {
    val pre = lens <*> LensId[A]()
    (pre >> lab).action
  }
}