package learner.utils

import learner.utils.FreeCornering.compFreeCornering
import learner.utils.FreeCornering.eraseUnit
import learner.utils.FreeCornering.MSL2FC

trait FreeCornering[A <: Corn, B <: Corn]{
  type Araw <: Corn
  type Braw <: Corn
  val msl : MSLens[Araw, Braw]
}

object FreeCornering{
  def MSL2FC[A <: Corn, B<: Corn](msl : MSLens[A,B]) = new FreeCornering[eraseUnit[A], eraseUnit[B]] {
    type Araw = A
    type Braw = B
    override val msl: MSLens[A, B] = msl
  }

  transparent inline def comp[A<:Corn,B<:Corn,C<:Corn](fc1 : FreeCornering[A,B], fc2 : FreeCornering[B,C]) = ${FreeCorneringMacro.compImpl[A,B,C, fc1.Araw, fc1.Braw, fc2.Araw, fc2.Braw]('fc1,'fc2)}
  transparent inline def compFreeCornering[A <: Corn, B1 <: Corn, B2 <: Corn, C <: Corn](msl1 : MSLens[A,B1], msl2 : MSLens[B2, C]) = ${FreeCorneringMacro.compFreeCorneringImpl[A,B1,B2, C]('msl1, 'msl2)}
  
  type eraseUnit[A <: Corn] <: Corn = A match{
    case Fd[0] => A
    case Bd[0] => A
    case Dire => A
    case l <*> r => (eraseUnit[l], eraseUnit[r]) match{
      case (Fd[0], Fd[0]) => Fd[0]
      case (Bd[0], Bd[0]) => Bd[0]
      case (Fd[0], Bd[0]) => Fd[0] 
      case (Bd[0], Fd[0]) => Fd[0]
      case (Fd[0], Corn) => eraseUnit[r]
      case (Bd[0], Corn) => eraseUnit[r]
      case (Corn, Fd[0]) => eraseUnit[l]
      case (Corn, Bd[0]) => eraseUnit[l]
      case (Corn, Corn) => eraseUnit[l] <*> eraseUnit[r]
    }
  }
}

object testFC extends App{

}

transparent inline def test[A<:Corn, B1<:Corn, B2<:Corn, C<:Corn] = ${FreeCorneringMacro.testTypeFunc[A,B1,B2, C]}