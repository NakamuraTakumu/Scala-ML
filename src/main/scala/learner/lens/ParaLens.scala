package learner.lens

import learner.lens.Lens
import learner.utils.*
import learner.utils.given

trait ParaLens[P <: Int, A <: Int, B <: Int](using toI[P], toI[A], toI[B]) {
  type paramT = P
  type inputT = A
  type outputT = B

  def paramLength: Int = toI[P]

  def g(p: Reals[P], a: Reals[A]): Reals[B] = runner(p++a)._1

  def p(p: Reals[P], a: Reals[A], b: Reals[B]): (Reals[P], Reals[A]) = runner(p++a)._2(b).split[P,A]

  def runner : ((Reals[P+A])) => (Reals[B], Reals[B] => (Reals[P+A])) = (pa : (Reals[P+A])) => {
    val (param,a) = pa.split[P,A]
    (g(param,a), (b : Reals[B]) => {
      val (p2, a2) = p(param, a, b)
      p2 ++ a2
    })
  }

  def >>[Q <: Int, C <: Int](lbc: ParaLens[Q, B, C])(using toI[Q + P], toI[Q], toI[C]): ParaLensComp[A, B, C, P, Q] = ParaLensComp(this, lbc)


  def prodWith[C <: Int, D <: Int, Q <: Int](lens: ParaLens[Q, C, D])(using toI[C], toI[D], toI[Q]) = ParaLensMonProd(this, lens)

  def parallel[N <: Int](using toI[N]): ParaLens[N * P, N * A, N * B] = ParaLensParallel(this)

  def appendReparam[Q <: Int](l: Lens[Q, P])(using toI[Q]): ParaLens[Q, A, B] = ParaLensReparam(this, l)

  def conversion[P2 <: Int : toI, A2 <: Int : toI, B2 <: Int : toI](using P =%= P2, A =%= A2, B =%= B2): ParaLens[P2, A2, B2] = this
}

case class ParaLensComp[A <: Int : toI, B <: Int : toI, C <: Int : toI, P <: Int : toI, Q <: Int : toI](lab: ParaLens[P, A, B], lbc: ParaLens[Q, B, C]) extends ParaLens[Q + P, A, C] {
  override def runner: ((Reals[Q + P + A])) => (Reals[C], Reals[C] => (Reals[Q + P + A])) = (qpa : (Reals[Q + P + A])) => {
    val (qp, a) = qpa.split[Q+P, A]
    val (q, p) = qp.split[Q,P]
    val (b, runnerb) = lab.runner(p++a)
    val (c, runnerc) = lbc.runner(q++b)
    (c, (c: Reals[C]) => {
      val (q2, b2) = runnerc(c).split[Q,B]
      val (p2, a2) = runnerb(b2).split[P,A]
      (q2 ++ p2 ++ a2)
    })
  }
}

case class ParaLensMonProd[A <: Int : toI, B <: Int : toI, C <: Int : toI, D <: Int : toI, P <: Int : toI, Q <: Int : toI](lab: ParaLens[P, A, B], lcd: ParaLens[Q, C, D]) extends ParaLens[P + Q, A + C, B + D] {
  override def runner: Reals[P + Q + (A + C)] => (Reals[B + D], Reals[B + D] => Reals[P + Q + (A + C)]) =  (pqac : (Reals[P + Q + (A + C)])) =>{
      given (P + Q + (A + C) =%= P + Q + A + C) with {}
      val (pq, ac) = pqac.split[P+Q, A+C]
      val (p,q) = pq.split[P,Q]
      val (a,c) = ac.split[A,C]

      val (b, runnerb) = lab.runner(p ++ a)
      val (d, runnerd) = lcd.runner(q ++ c)
      (b ++ d, (bd : Reals[B+D]) => {
        val (b2, d2) = bd.split[B,D]
        val (p2,a2) = runnerb(b).split[P,A]
        val (q2, c2) = runnerd(d).split[Q,C]
        (p2 ++ q2 ++ (a2 ++ c2))
      })
    }

}

case class ParaLensParallel[N <: Int : toI, P <: Int : toI, A <: Int : toI, B <: Int : toI](lab: ParaLens[P, A, B]) extends ParaLens[N * P, N * A, N * B] {
  override def runner: ((Reals[N * P + N * A])) => (Reals[N * B], Reals[N * B] => (Reals[N * P + N * A])) = (npna:(Reals[N * P + N * A])) => {
    val (np, na) = npna.split[N*P, N*A]
    val ps = np.divide[N,P]
    val as = na.divide[N,A]
    val bs_raw = Array.ofDim[Reals[B]](toI[N])
    val bs_runner_raw = Array.ofDim[Reals[B] => (Reals[P+A])](toI[N])
    Range(0, toI[N]).foreach(i => {
      val (b, runnerb) = lab.runner(ps(i) ++ as(i))
      bs_raw(i) = b
      bs_runner_raw(i) = runnerb
    })
    val bs = SizedArray[N, Reals[B]](bs_raw*).flatten[B, Double]
    (bs, (nb: Reals[N*B]) => {
      val bs2 = nb.divide[N,B]
      val ps2_raw = Array.ofDim[Reals[P]](toI[N])
      val as2_raw = Array.ofDim[Reals[A]](toI[N])
      Range(0, toI[N]).foreach(i => {
        val (ps2, as2) = bs_runner_raw(i)(bs2(i)).split[P,A]
        ps2_raw(i) = ps2
        as2_raw(i) = as2
      })
      val ps2 = SizedArray[N,Reals[P]](ps2_raw*).flatten[P, Double]
      val as2 = SizedArray[N,Reals[A]](as2_raw*).flatten[A, Double]
      ps2++ as2
    })
  }
}

case class ParaLensReparam[Q <: Int : toI, P <: Int : toI, A <: Int : toI, B <: Int : toI](lab: ParaLens[P, A, B], lens: Lens[Q, P]) extends ParaLens[Q, A, B] {
  override def runner: ((Reals[Q+A])) => (Reals[B], Reals[B] => (Reals[Q+A])) = (qa:(Reals[Q+A])) => {
    // val (q,a) = qa.split[Q,A]
    // val (p, runnerp) = lens.runner(q)
    // val (b,runnerb) = lab.runner(p ++ a)
    // (b, (b2 : Reals[B]) =>{
    //   val (p2, a2) = runnerb(b2).split[P,A]
    //   val q2 = runnerp(p2)
    //   q2 ++ a2
    // })
    0.asInstanceOf
  }
}