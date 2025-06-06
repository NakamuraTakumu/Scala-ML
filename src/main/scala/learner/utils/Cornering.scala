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
  // test1
  // inline def test1 = {
  //   val lens1 : MorC[Fd[1] :|: Bd[1] :|: CUn, Fd[1] :|: Bd[1] :|: CUn] = new MorC[Fd[1] :|: Bd[1] :|: CUn, Fd[1] :|: Bd[1] :|: CUn] {
  //   override def action: actionT[Fd[1] :|: Bd[1] :|: CUn, Fd[1] :|: Bd[1] :|: CUn] = x =>{
  //     (Reals(x(0) * 2), new MorC[Bd[1] :|: CUn, Bd[1] :|: CUn] {
  //       override def action: actionT[Bd[1] :|: CUn, Bd[1] :|: CUn] = y => Reals(x(0) + y(0))
  //     })
  //   }
  //   }

  //   val lens2 : MorC[Fd[1] :|: Bd[1] :|: CUn, Fd[1] :|: Bd[1] :|: CUn] = new MorC[Fd[1] :|: Bd[1] :|: CUn, Fd[1] :|: Bd[1] :|: CUn] {
  //     override def action: actionT[Fd[1] :|: Bd[1] :|: CUn, Fd[1] :|: Bd[1] :|: CUn] = x =>{
  //       (Reals(x(0) * 4), new MorC[Bd[1] :|: CUn, Bd[1] :|: CUn] {
  //         override def action: actionT[Bd[1] :|: CUn, Bd[1] :|: CUn] = y => Reals(x(0) - y(0))
  //       })
  //     }
  //   }

  //   val lens12 = MorC.comp(lens1, lens2)
  //   val (output,remain) = lens12.action.apply(Reals(1))
  //   println(output)
  //   println(remain.action.apply(Reals(1)))

  //   println("------------------------------")
  //   val lensl12 = MorC.laminate(lens1, lens2)
  //   val (output12, remain12) = lensl12.action.apply(Reals(1,1))
  //   println(output12)
  //   println(remain12.action.apply(Reals(1,1)))
  //   println("------------------------------")
  //   val (output1, remain1) = lens1.action.apply(Reals(1))
  //   println(output1)
  //   println(remain1.action.apply(Reals(1)))
  //   println("------------------------------")
  //   val (output2, remain2) = lens2.action.apply(Reals(1))
  //   println(output2)
  //   println(remain2.action.apply(Reals(1)))
  // }
  // // summon[test3 =:= Fd[10] :: Bd[10] :: Fd[4] :: Bd[4]]
  // // val test : (Fd[4] :: Bd[4]) = 5
  // println(2145)
  // // val t : RunnerType[Fd[1] :|: Bd[2] :|: CUn, Fd[3] :|: Bd[4] :|: CUn] = 5.asInstanceOf[Reals[1] => (Reals[3], Reals[4] => Reals[2])]
  // // val t2 : RunnerType[Fd[1] :|: Fd[2] :|: CUn, Fd[3] :|: Fd[4] :|: CUn] = 5.asInstanceOf[Reals[1] => (Reals[3], Reals[2] => Reals[4])]
  // val t3 : MorC[Fd[1] :|: Bd[3] :|: CUn, Fd[2] :|: Bd[4] :|: CUn] = 3.asInstanceOf
  // val (_ , t4) = t3.action(Reals[1](3))
  // val t5 = t4.action(Reals[4](4))
  // val t6 = MorFd((x: Reals[4]) => x.map(a => 2*a))
  // val t7 = MorFd((x: Reals[4]) => x.map(a => a+1))
  // val t8 = MorC.comp(t6, t7)
  // val t9 = t8.action.apply(Reals[4](3,5,6,2))
  // println(t9)

  // val lens1 = new Lens[1, 1]{
  //   override def g(a: Reals[1]): Reals[1] = a.map(x => 2*x)
  //   override def p(a: Reals[1], b: Reals[1]): Reals[1] = Reals[1](a(0) + b(0))
  // }.getMorC

  // val lens2 = new Lens[1, 1]{
  //   override def g(a: Reals[1]): Reals[1] = a.map(x => 3*x)
  //   override def p(a: Reals[1], b: Reals[1]): Reals[1] = Reals[1](a(0) - b(0))
  // }.getMorC

  // val lens12 = MorC.comp(lens1,lens2)

  // val (output, remain) = lens12.action.apply(Reals(4))
  // print(output)
  // print(remain.action.apply(Reals(2)))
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

// case class MorFd[A <: Int : toI, B <: Int : toI](f: Reals[A] => Reals[B]) extends MorC[Fd[A] :|: CUn, Fd[B] :|: CUn]{
//   override inline def action = f
// }

// case class MorBd[A <: Int : toI, B <: Int : toI](f: Reals[A] => Reals[B]) extends MorC[Bd[B] :|: CUn, Bd[A] :|: CUn]{
//   override inline def action = f
// }

// case class CounitC[A <: Int : toI]() extends MorC[Fd[A] :|: Bd[A] :|: CUn, Fd[0] :|: Bd[0] :|: CUn]{
//   override inline def action = (input1 : Reals[A]) => {
//     (Reals.empty, new MorC[Bd[A] :|: CUn, Bd[0] :|: CUn] {
//       override def action = (input2: Reals[0]) => input1
//     })
//   }
// }

// case class UnitC[A <: Int : toI]() extends MorC[Bd[0] :|: Fd[0] :|: CUn, Bd[A] :|: Fd[A] :|: CUn]{
//   override inline def action = (input1 : Reals[A]) => {
//     (Reals.empty, new MorC[Fd[0] :|: CUn, Fd[A] :|: CUn] {
//       override def action = (input2: Reals[0]) => input1
//     })
//   }
// }