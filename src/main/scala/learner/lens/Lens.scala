package learner.lens

import learner.utils.*

import scala.language.implicitConversions
import scala.util.Random
import learner.utils.given
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}

trait Lens[A <: Int, B <: Int](using toI[A], toI[B]) extends CornSystem[Fd[A] :: Bd[A], Fd[B] :: Bd[B]]{
  def g(a: Reals[A]): Reals[B]

  def p(a: Reals[A], b: Reals[B]): Reals[A]

  def >>[C <: Int](lbc: Lens[B, C])(using toI[C]): Lens[A, C] = LensComp(this, lbc)

  def prodWith[C <: Int, D <: Int](lens: Lens[C, D])(using toI[C], toI[D]): Lens[A + C, B + D] = LensMonProd(this, lens)

  def toPara: ParaLensObv[A, B] = ParaLensObv(this)

  def conversion[A2 <: Int : toI, B2 <: Int : toI](using A =%= A2, B =%= B2): Lens[A2, B2] = this

  override type base = Bd[A] :: Fd[B] :: Bd[B] :: Fd[A]

  override def run: Corn2Comb[base] = {
    type output = Reals[A] => (Reals[B], Reals[B] => (Reals[A], Reals[0]))
    summon[output =:= Corn2Comb[base]]
    (x : Reals[A]) => (g(x), (y : Reals[B]) => (p(x,y), Reals.empty))
  }
}

case class ParaLensObv[A <: Int : toI, B <: Int : toI](lab: Lens[A, B]) extends ParaLens[0, A, B] {
  override def g(p: Reals[0], a: Reals[A]): Reals[B] = lab.g(a)

  override def p(p: Reals[0], a: Reals[A], b: Reals[B]): (Reals[0], Reals[A]) = (p, lab.p(a, b))
}

case class LensComp[A <: Int : toI, B <: Int : toI, C <: Int : toI](lab: Lens[A, B], lbc: Lens[B, C]) extends Lens[A, C] {
  override def g(a: Reals[A]): Reals[C] = lbc.g(lab.g(a))

  override def p(a: Reals[A], c: Reals[C]): Reals[A] = {
    val b = lab.g(a)
    lab.p(a, lbc.p(b, c))
  }
}

case class LensMonProd[A <: Int : toI, B <: Int : toI, C <: Int : toI, D <: Int : toI](lab: Lens[A, B], lcd: Lens[C, D]) extends Lens[A + C, B + D] {
  override def g(a: Reals[A + C]): Reals[B + D] = Reals.prodWith(lab.g, lcd.g).apply(a)

  override def p(a: Reals[A + C], b: Reals[B + D]): Reals[A + C] = {
    var outa: Reals[A] = null
    var outc: Reals[C] = null
    Range(0, 2).foreach(i => {
      if (i == 0) outa = lab.p(a.take[A], b.take[B])
      else outc = lcd.p(a.takeRight[C], b.takeRight[D])
    })
    outa ++ outc
  }
}