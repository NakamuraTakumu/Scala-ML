package learner.lens

import learner.utils.*

import scala.language.implicitConversions
import scala.util.Random
import learner.utils.given
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}

trait Lens[A <: Int, B <: Int](using toI[A], toI[B]){
  def runner : Reals[A] => (Reals[B] , (Reals[B] => Reals[A])) = (a : Reals[A]) => {
    (g(a), (b : Reals[B]) => p(a,b))
  }
  
  def g(a: Reals[A]): Reals[B] = runner(a)._1

  def p(a: Reals[A], b: Reals[B]): Reals[A] = runner(a)._2.apply(b) 

  def >>[C <: Int](lbc: Lens[B, C])(using toI[C]): Lens[A, C] = LensComp(this, lbc)

  def prodWith[C <: Int, D <: Int](lens: Lens[C, D])(using toI[C], toI[D]): Lens[A + C, B + D] = LensMonProd(this, lens)

  def toPara: ParaLensObv[A, B] = ParaLensObv(this)

  def conversion[A2 <: Int : toI, B2 <: Int : toI](using A =%= A2, B =%= B2): Lens[A2, B2] = this
}

case class ParaLensObv[A <: Int : toI, B <: Int : toI](lab: Lens[A, B]) extends ParaLens[0, A, B] {
  override def g(p: Reals[0], a: Reals[A]): Reals[B] = lab.g(a)

  override def p(p: Reals[0], a: Reals[A], b: Reals[B]): (Reals[0], Reals[A]) = (p, lab.p(a, b))
}

case class LensComp[A <: Int : toI, B <: Int : toI, C <: Int : toI](lab: Lens[A, B], lbc: Lens[B, C]) extends Lens[A, C] {
  override def runner: Reals[A] => (Reals[C], Reals[C] => Reals[A]) = (a : Reals[A]) => {
    val (b, atoB) = lab.runner(a)
    val (c, btoC) = lbc.runner(b)
    (c, atoB.compose(btoC))
  }
}

case class LensMonProd[A <: Int : toI, B <: Int : toI, C <: Int : toI, D <: Int : toI](lab: Lens[A, B], lcd: Lens[C, D]) extends Lens[A + C, B + D] {
  override def runner: Reals[A + C] => (Reals[B + D], Reals[B + D] => Reals[A + C]) = (ac : Reals[A+C]) => {
    val (a,c) = ac.split[A,C]
    val (b2, runnerB) = lab.runner(a)
    val (d2, runnerD) = lcd.runner(c)
    (b2 ++ d2, (bd : Reals[B+D]) => {
      val (b, d) = bd.split[B, D]
      runnerB(b)++ runnerD(d)
    })
  }
}