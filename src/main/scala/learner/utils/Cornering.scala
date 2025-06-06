package learner.utils

import learner.utils.MorC.Input
import learner.utils.MorC.Output
import learner.utils.MorC.RunnerResult
import learner.lens.Lens
import learner.utils.MorC.actionT


class Cornering {

}



trait DireEq[A <: Dire, B <: Dire]{}
given [N<:Int, M<:Int] (using N =%= M) : DireEq[Fd[N], Fd[M]] with {}
given [N<:Int, M<:Int] (using N =%= M) : DireEq[Bd[N], Bd[M]] with {}

trait CornEq[A <: Corn, B <: Corn]{}
given [A <: Dire, B <: Dire, As <:Corn, Bs <:Corn](using DireEq[A,B], CornEq[As, Bs]) : CornEq[A :|: As, B :|: Bs] with {}
given CornEq[CUn, CUn] with {}

given morCConv[A1 <: Corn, A2 <: Corn, B1 <:Corn, B2 <: Corn](using CornEq[A1, A2], CornEq[B1, B2]) : Conversion[MorC[A1,B1], MorC[A2,B2]] with {
  override def apply(x: MorC[A1, B1]): MorC[A2, B2] = x.asInstanceOf
}

sealed trait Corn
case class :|:[EL <: Dire, HL <: Corn]() extends Corn
case class CUn() extends Corn

type CHead[A <: Corn] <: Dire = A match { case a :|: as => a}
type CTail[A <: Corn] <: Corn = A match { case a :|: as => as}

sealed trait Dire
case class Fd[N <: Int : toI]() extends Dire
case class Bd[N <: Int : toI]() extends Dire

type IntFromDire[A <: Dire] <: Int = A match {
  case Fd[n] => n
  case Bd[n] => n
}

object Test extends App{

}

trait MorC[A <: Corn, B <: Corn](){
  def action : MorC.actionT[A,B]
  inline def >>[C <: Corn](mor2 : MorC[B,C]) = MorC.comp(this, mor2)
  inline def <*> [C <: Corn, D <: Corn](mor2 : MorC[C,D]) = MorC.laminate(this, mor2)
  inline def \/ [C <: Corn, D <: Corn](mor2 : MorC[C,D]) = MorC.seq(this, mor2)

  def conversion[A2 <:Corn, B2 <: Corn](using CornEq[A, A2], CornEq[B, B2]) : MorC[A2, B2] = this
}

object MorC{
  inline def comp[A <: Corn, B <: Corn, C <: Corn](mor1 : MorC[A,B], mor2 : MorC[B,C]) = ${compActionImpl[A,B,C]('{mor1.action}, '{mor2.action})}
  inline def laminate[A <: Corn, B <: Corn, C <: Corn, D <: Corn](mor1 : MorC[A,B], mor2 : MorC[C,D]) = ${laminateActionImpl[A,B,C,D]('{mor1.action}, '{mor2.action})}
  inline def seq[A <: Corn, B <: Corn, C <: Corn, D <: Corn](mor1 : MorC[A,B], mor2 : MorC[C,D]) = ${laminateActionImpl[A,B,C,D]('{mor1.action}, '{mor2.action})}
  
  
  type Laminate[A<:Corn, B<:Corn] <: Corn = (A,B) match {
    case (a :|: as, b :|: bs) => (a, b) match{
      case (Fd[n], Fd[m]) => Fd[n+m] :|: Laminate[as, bs]
      case (Bd[n], Bd[m]) => Bd[n+m] :|: Laminate[as, bs]
      case _ => Nothing
    }
    case (CUn, CUn) => CUn
    case _ => Nothing
  }

  type actionT[A<:Corn, B<:Corn] = Input[A,B] => RunnerResult[A,B]

  type Input[A<:Corn, B<:Corn] <: Reals[?] = (A,B) match{
    case (a :|: as, b :|: bs) => (a, b) match{
      case (Fd[n], Fd[m]) => Reals[n]
      case (Bd[n], Bd[m]) => Reals[m]
      case _ => Nothing
    }
    case (CUn,CUn) => Reals[0]
    case _ => Nothing
  }
  type Output[A<:Corn, B<:Corn] <: Reals[?] = (A,B) match{
    case (a :|: as, b :|: bs) => (a, b) match{
      case (Fd[n], Fd[m]) => Reals[m]
      case (Bd[n], Bd[m]) => Reals[n]
      case _ => Nothing
    }
    case (CUn,CUn) => Reals[0]
    case _ => Nothing
  }

  type Remain[A<:Corn, B<:Corn] <: MorC[?,?] = (A,B) match{
    case (a :|: as, b :|: bs) => (as, bs) match{
      case (a2 :|: as2, b2 :|: bs2) => MorC[a2 :|: as2, b2 :|: bs2]
      case _ => Nothing
    }
    case _ => Nothing
  }

  type RunnerResult[A<:Corn, B<:Corn] = (A, B) match{
    case (a :|: as, b :|: bs) => (as, bs) match{
      case (a2 :|: as2, b2 :|: bs2) => (Output[A,B], Remain[A,B])
      case (CUn, CUn) => Output[A,B]
      case _ => Nothing
    }
    case _ => Nothing
  }
}
