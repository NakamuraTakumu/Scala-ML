package learner.utils

sealed class Corn

case class :::[+A <: DireInt, +HL <: Corn]() extends Corn

case class CU() extends Corn

type FlipDire[A <: DireInt] <: DireInt = A match {
  case Fd[n] => Bd[n]
  case Bd[n] => Fd[n]
}

sealed class DireInt
case class Fd[A <: Int]() extends DireInt
case class Bd[A <: Int]() extends DireInt

type ::[A <: DireInt, B <: DireInt | Corn] <: Corn = B match {
  case Corn => A ::: B
  case DireInt => A ::: B ::: CU
}

trait CornSystem[A <: Corn, B <: Corn]{
  type t[A <: Corn, B <: Corn] <:Corn = (A, B) match {
    case (a ::: as, b ::: bs) => (FlipDire[a] ::: t[as, B]) | (b ::: t[A, bs])
    case (a ::: as, CU) => (FlipDire[a] ::: t[as, CU])
    case (CU, b ::: bs) => (b ::: t[CU, bs])
    case (CU, CU) => CU
  }
  type base <: t[A,B]
  def run : Corn2Comb[base]

  def >>[C <: Corn](c: CornSystem[B,C]) ={
    val run1: Corn2Comb[base] = this.run
    val run2: Corn2Comb[c.base] = c.run
  }
}

type Corn2Comb[A<: Corn] = A match {
  case a ::: as => a match{
    case Bd[n] => Reals[n] => Corn2Comb[as]
    case Fd[n] => (Reals[n], Corn2Comb[as])
  }
  case CU => Reals[0]
}

