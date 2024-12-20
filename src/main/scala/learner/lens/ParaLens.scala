package learner.lens

import learner.lens.Lens
import learner.utils.*
import learner.utils.given

trait ParaLens[P <: Int, A <: Int, B <: Int](using toI[P], toI[A], toI[B]) extends CornSystem[Fd[P+A] :: Bd[P+A], Fd[B] :: Bd[B]]{
  type paramT = P
  type inputT = A
  type outputT = B
  override type base = Bd[P+A] :: Fd[B] :: Bd[B] :: Fd[P+A]
  def paramLength: Int = toI[P]

  def g(p: Reals[P], a: Reals[A]): Reals[B]

  def p(p: Reals[P], a: Reals[A], b: Reals[B]): (Reals[P], Reals[A])

  def calc(p: Reals[P], a: Reals[A], b: Reals[B]): (Reals[P], Reals[A], Reals[B]) = {
    val b2 = this.g(p, a)
    val (p2, a2) = this.p(p, a, b)
    (p2, a2, b2)
  }

  def >>[Q <: Int, C <: Int](lbc: ParaLens[Q, B, C])(using toI[Q + P], toI[Q], toI[C]): ParaLensComp[A, B, C, P, Q] = ParaLensComp(this, lbc)

  def prodWith[C <: Int, D <: Int, Q <: Int](lens: ParaLens[Q, C, D])(using toI[C], toI[D], toI[Q]) = ParaLensMonProd(this, lens, true)

  def prodWithSeq[C <: Int, D <: Int, Q <: Int](lens: ParaLens[Q, C, D])(using toI[C], toI[D], toI[Q]) = ParaLensMonProd(this, lens, false)

  def parallel[N <: Int](using toI[N]): ParaLens[N * P, N * A, N * B] = ParaLensParallel(this)

  def appendReparam[Q <: Int](l: Lens[Q, P])(using toI[Q]): ParaLens[Q, A, B] = ParaLensReparam(this, l)

  def conversion[P2 <: Int : toI, A2 <: Int : toI, B2 <: Int : toI](using P =%= P2, A =%= A2, B =%= B2): ParaLens[P2, A2, B2] = this

  override def run: Corn2Comb[Bd[P + A] :: Fd[B] :: Bd[B] :: Fd[P + A]] = {
    type output = Reals[P+A] => (Reals[B], Reals[B] => (Reals[P+A], Reals[0]))
    summon[output =:= Corn2Comb[base]]
    (x: Reals[P+A]) => {
      val (param,a) = x.split[P,A]
      (g(param,a), (y: Reals[B]) => {
        val (p2, a2) = p(param, a, y)
        (p2 ++ a2, Reals.empty)
      })
    }
  }
}

case class ParaLensComp[A <: Int : toI, B <: Int : toI, C <: Int : toI, P <: Int : toI, Q <: Int : toI](lab: ParaLens[P, A, B], lbc: ParaLens[Q, B, C]) extends ParaLens[Q + P, A, C] {

  override def g(qp: Reals[Q + P], a: Reals[A]): Reals[C] = {
    val q = qp.take[Q]
    val p = qp.takeRight[P]
    lbc.g(q, lab.g(p, a))
  }

  override def p(qp: Reals[Q + P], a: Reals[A], c: Reals[C]): (Reals[Q + P], Reals[A]) = {
    val q = qp.take[Q]
    val p = qp.takeRight[P]
    val b = lab.g(p, a)
    val qb = lbc.p(q, b, c)
    val pa = lab.p(p, a, qb._2)
    (qb._1 ++ pa._1, pa._2)
  }
}

case class ParaLensMonProd[A <: Int : toI, B <: Int : toI, C <: Int : toI, D <: Int : toI, P <: Int : toI, Q <: Int : toI](lab: ParaLens[P, A, B], lcd: ParaLens[Q, C, D], par: Boolean) extends ParaLens[P + Q, A + C, B + D] {
  override def g(p: Reals[P + Q], a: Reals[A + C]): Reals[B + D] = {
    var outb: Reals[B] = null
    var outd: Reals[D] = null
    val f: Int => Unit = i => {
      if (i == 0) outb = lab.g(p.take[P], a.take[A])
      else outd = lcd.g(p.takeRight[Q], a.takeRight[C])
    }

    if (par) Range(0, 2).foreach(f)
    else Range(0, 2).foreach(f)

    outb ++ outd
  }

  override def p(p: Reals[P + Q], a: Reals[A + C], b: Reals[B + D]): (Reals[P + Q], Reals[A + C]) = {
    var outp: Reals[P] = null
    var outq: Reals[Q] = null
    var outa: Reals[A] = null
    var outc: Reals[C] = null
    val f: Int => Unit = i => {
      if (i == 0) {
        val t = lab.p(p.take[P], a.take[A], b.take[B])
        outp = t._1
        outa = t._2
      }
      else {
        val t = lcd.p(p.takeRight[Q], a.takeRight[C], b.takeRight[D])
        outq = t._1
        outc = t._2
      }
    }
    if (par) Range(0, 2).foreach(f)
    else Range(0, 2).foreach(f)

    (outp ++ outq, outa ++ outc)
  }
}

case class ParaLensParallel[N <: Int : toI, P <: Int : toI, A <: Int : toI, B <: Int : toI](lab: ParaLens[P, A, B]) extends ParaLens[N * P, N * A, N * B] {
  override def g(p: Reals[N * P], a: Reals[N * A]): Reals[N * B] = {
    val output = Range(0, toI[N]).flatMap(i => {
      val slice_p: Reals[P] = p.slice[P](i * toI[P], (i + 1) * toI[P])
      val slice_a: Reals[A] = a.slice[A](i * toI[A], (i + 1) * toI[A])
      lab.g(slice_p, slice_a)
    }).toArray
    Reals(output *)
  }

  override def p(p: Reals[N * P], a: Reals[N * A], b: Reals[N * B]): (Reals[N * P], Reals[N * A]) = {
    val output = Range(0, toI[N]).map(i => {
      val slice_p: Reals[P] = p.slice[P](i * toI[P], (i + 1) * toI[P])
      val slice_a: Reals[A] = a.slice[A](i * toI[A], (i + 1) * toI[A])
      val slice_b: Reals[B] = b.slice[B](i * toI[B], (i + 1) * toI[B])
      lab.p(slice_p, slice_a, slice_b)
    }).seq.unzip
    (SizedArray(output._1.toArray *).flatten, SizedArray(output._2.toArray *).flatten)
  }
}

case class ParaLensReparam[Q <: Int : toI, P <: Int : toI, A <: Int : toI, B <: Int : toI](lab: ParaLens[P, A, B], lens: Lens[Q, P]) extends ParaLens[Q, A, B] {

  override def g(q: Reals[Q], a: Reals[A]): Reals[B] = lab.g(lens.g(q), a)

  override def p(q: Reals[Q], a: Reals[A], b: Reals[B]): (Reals[Q], Reals[A]) = {
    val p = lens.g(q)
    val (p2, a2) = lab.p(p, a, b)
    (lens.p(q, p2), a2)
  }
}