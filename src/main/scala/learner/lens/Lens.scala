package learner.lens

import learner.utils.*

import scala.language.implicitConversions
import scala.util.Random
import learner.utils.given
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}
import learner.utils.*
import learner.utils.MSLens.ActionT

trait Lens[A <: Int, B <: Int](using toI[A], toI[B]) extends MSLens[Fd[A] <*> Bd[A], Fd[B] <*> Bd[B]]{
  override def act: ActionT[Fd[A] <*> Bd[A], Fd[B] <*> Bd[B]] = (a : Reals[A]) => {
    (g(a), MSLens[Bd[A],Bd[B]]((b : Reals[B]) => p(a,b)))
  }
  def asMorC : MSLens[Fd[A] <*> Bd[A], Fd[B] <*> Bd[B]] = this
  
  def g(a: Reals[A]): Reals[B] = act(a)._1

  def p(a: Reals[A], b: Reals[B]): Reals[A] = act(a)._2.act(b) 

  inline def >>[B2 <: Int : toI, C <: Int : toI](lbc: Lens[B2, C])(using B =%= B2)= LensComp(this, lbc.conversion[B, C])
  inline def >>[C <: Int : toI](lbc: Lens[B, C])= LensComp(this, lbc)

  inline def <*> [C <: Int : toI, D <: Int : toI](lens: Lens[C, D]) = LensMonProd(this, lens)

  def toPara: ParaLensObv[A, B] = ParaLensObv(this)

  def conversion[A2 <: Int : toI, B2 <: Int : toI](using A =%= A2, B =%= B2): Lens[A2, B2] = this
}

given lensConv[A <: Int : toI, B <: Int : toI, A2 <: Int : toI, B2 <: Int : toI](using A =%= A2, B =%= B2)
: Conversion[Lens[A, B], Lens[A2, B2]] with
  def apply(l: Lens[A, B]): Lens[A2, B2] = l.asInstanceOf[Lens[A2, B2]]

case class ParaLensObv[A <: Int : toI, B <: Int : toI](lab: Lens[A, B]) extends ParaLens[0, A, B] {
  override def g(p: Reals[0], a: Reals[A]): Reals[B] = lab.g(a)

  override def p(p: Reals[0], a: Reals[A], b: Reals[B]): (Reals[0], Reals[A]) = (p, lab.p(a, b))
}

case class LensMonProd[A <: Int : toI, B <: Int : toI, C <: Int : toI, D <: Int : toI](lab: Lens[A, B], lcd: Lens[C, D]) extends Lens[A + C, B + D] {
  override def act: ActionT[Fd[A + C] <*> Bd[A + C], Fd[B + D] <*> Bd[B + D]] = MSLens.laminateMSLens(lab,lcd).act
}

case class LensComp[A <: Int : toI, B <: Int : toI, C <: Int : toI](lab: Lens[A, B], lbc: Lens[B, C]) extends Lens[A, C] {
  override def act: ActionT[Fd[A] <*> Bd[A], Fd[C] <*> Bd[C]] = MSLens.compMSLens(lab, lbc).act
}