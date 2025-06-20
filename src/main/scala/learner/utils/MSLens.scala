package learner.utils
import learner.utils.MSLensMacro
import learner.utils.MSLens.ActionT
import learner.utils.MSLens.Laminate
import learner.utils.MSLens.Concat

sealed trait Corn
case class <*>[A <: Dire, B <: Corn | Dire]() extends Corn
sealed trait Dire extends Corn
case class Fd[N <: Int : toI]() extends Dire
case class Bd[N <: Int : toI]() extends Dire

// type test = <*>[Fd[0], test] | Fd[0]

trait DireEq[A <: Dire, B <: Dire]{}
given [N<:Int, M<:Int] (using N =%= M) : DireEq[Fd[N], Fd[M]] with {}
given [N<:Int, M<:Int] (using N =%= M) : DireEq[Bd[N], Bd[M]] with {}

trait CornEq[A <: Corn, B <: Corn]{}
given [A <: Dire, B <: Dire, As <: Corn, Bs <: Corn](using DireEq[A,B], CornEq[As, Bs]) : CornEq[A <*> As, B <*> Bs] with {}
given [A <: Dire, B <: Dire](using DireEq[A,B]) : CornEq[A, B] with {}


object testMSLens extends App{
  type test = Fd[1] <*> Fd[3]
  type test2 = Fd[1] <*> test
}
  // type t = Fd[1]
  // val mslens1 = MSLens[t,t](x => Reals[1](x(0) + 10))
  // val mslens11 = mslens1 <*> mslens1
  // val t = mslens11.act(Reals[1](1))
  // println(t._1)
  // println(t._2.act(Reals[1](1)))


given morCConv[A1 <: Corn, A2 <: Corn, B1 <:Corn, B2 <: Corn](using CornEq[A1, A2], CornEq[B1, B2]) : Conversion[MSLens[A1,B1], MSLens[A2,B2]] with {
  override def apply(x: MSLens[A1, B1]): MSLens[A2, B2] = x.asInstanceOf
}

trait MSLens[A <: Corn, B <: Corn]{
  def act: ActionT[A,B]
  def conversion[A2 <: Corn, B2 <: Corn](using CornEq[A, A2], CornEq[B, B2]) : MSLens[A2,B2] = morCConv[A,A2,B,B2](this)
  inline def >>[C <: Corn](msl : MSLens[B,C]) : MSLens[A,C] = MSLens.compMSLens[A,B,C](this,msl)
  inline def ||[C <: Corn, D <: Corn](msl : MSLens[C,D]) : MSLens[Laminate[A,C],Laminate[B,D]] = MSLens.laminateMSLens(this,msl) 
  inline def <*>[C <: Corn, D <: Corn](msl : MSLens[C,D]) : MSLens[Concat[A,C], Concat[B,D]] = MSLens.monProdMSLens(this, msl)
}

// case class unitLineFd() extends IdFd[0]{
//   override def act: ActionT[Fd[0], Fd[0]] = x => x
// }

// case class unitLineBd() extends MSLens[Bd[0], Bd[0]]{
//   override def act: ActionT[Bd[0], Bd[0]] = x => x
// }

case class IdFd[N <: Int : toI]() extends MSLens[Fd[N], Fd[N]]{
  override def act: ActionT[Fd[N], Fd[N]] = x => x
}
case class IdBd[N <: Int : toI]() extends MSLens[Bd[N], Bd[N]]{
  override def act: ActionT[Bd[N], Bd[N]] = x => x
} 

object MSLens{
  def apply[A <:Corn, B<: Corn](action : ActionT[A, B])= new MSLens[A,B]{override def act = action}

  // //error : duplicate pattern variable
  // def test[A <:Corn, B<: Corn, C <: Corn](msl1 : MSLens[A,B], msl2 : MSLens[B,C])={
  //   (msl1, msl2) match{
  //     case (f : MSLens[Fd[n], Fd[m]], g : MSLens[Fd[m], Fd[l]]) => 0
  //   }
  // }

  transparent inline def compMSLens[A <: Corn, B <: Corn, C <: Corn](mor1 : MSLens[A,B], mor2 : MSLens[B,C]):MSLens[A,C] = ${MSLensMacro.compMSLensImpl[A,B,C]('mor1, 'mor2)}
  transparent inline def laminateMSLens[A <: Corn, B <: Corn, C <: Corn,D <: Corn](mor1 : MSLens[A,B], mor2 : MSLens[C,D]):MSLens[Laminate[A,C], Laminate[B,D]] = ${MSLensMacro.laminateMSLensImpl[A,B,C,D]('mor1, 'mor2)}
  transparent inline def monProdMSLens[A <: Corn, B <: Corn, C <: Corn,D <: Corn](mor1 : MSLens[A,B], mor2 : MSLens[C,D]):MSLens[Concat[A,C], Concat[B,D]] = ${MSLensMacro.monProdMSLensImpl[A,B,C,D]('mor1, 'mor2)}

  type Concat[A <: Corn, B <: Corn] <: Corn = A match{
    case Fd[n] => Fd[n] <*> B
    case Bd[n] => Bd[n] <*> B
    case l <*> r  => l <*> Concat[r, B]
  }

  type ActionT[A <: Corn, B <: Corn] = (A, B) match {
    case (a <*> as, b <*> bs) => (a, b) match{
      case (Fd[n], Fd[m]) => Reals[n] => (Reals[m], MSLens[as, bs])
      case (Bd[n], Bd[m]) => Reals[m] => (Reals[n], MSLens[as, bs])
    }
    case (Fd[n], Fd[m]) => Reals[n] => Reals[m]
    case (Bd[n], Bd[m]) => Reals[m] => Reals[n]
  }

  type Laminate[A<:Corn, B<:Corn] <: Corn = (A,B) match {
    case (a <*> as, b <*> bs) => (a, b) match{
      case (Fd[n], Fd[m]) => Fd[n+m] <*> Laminate[as, bs]
      case (Bd[n], Bd[m]) => Bd[n+m] <*> Laminate[as, bs]
    }
    case (Fd[n], Fd[m]) => Fd[n+m]
    case (Bd[n], Bd[m]) => Bd[n+m]
  }
}