package learner.utils

import learner.utils.MorC.Input
import learner.utils.MorC.Output
import learner.utils.MorC.RunnerResult


class Cornering {

}

sealed trait Corn
case class :|:[EL <: Dire, HL <: Corn]() extends Corn
case class CUn() extends Corn

type CHead[A <: Corn] <: Dire = A match { case a :|: as => a}
type CTail[A <: Corn] <: Corn = A match { case a :|: as => as}

sealed trait Dire
case class Fd[N <: Int]() extends Dire
case class Bd[N <: Int]() extends Dire

type RunnerType[A <: Corn, B <: Corn] = (A, B) match {
  case (a :|: as, b :|: bs) => (a, b, as, bs) match {
    case (Fd[n], Fd[m], a2 :|: as2, b2 :|: bs2) => Reals[n] => (Reals[m], RunnerType[as, bs])
    case (Bd[n], Bd[m], a2 :|: as2, b2 :|: bs2) => Reals[m] => (Reals[n], RunnerType[as, bs])
    case (Fd[n], Fd[m], CUn, CUn) => Reals[n] => (Reals[m])
    case (Bd[n], Bd[m], CUn, CUn) => Reals[m] => (Reals[n])
  }
  case (CUn, CUn) => Reals[0]
}

type CS[D <: Dire] = D :|: CUn

object Test extends App{
  // summon[test3 =:= Fd[10] :: Bd[10] :: Fd[4] :: Bd[4]]
  // val test : (Fd[4] :: Bd[4]) = 5
  println(2145)
  val t : RunnerType[Fd[1] :|: Bd[2] :|: CUn, Fd[3] :|: Bd[4] :|: CUn] = 5.asInstanceOf[Reals[1] => (Reals[3], Reals[4] => Reals[2])]
  val t2 : RunnerType[Fd[1] :|: Fd[2] :|: CUn, Fd[3] :|: Fd[4] :|: CUn] = 5.asInstanceOf[Reals[1] => (Reals[3], Reals[2] => Reals[4])]
  val t3 : MorC[Fd[1] :|: Bd[3] :|: CUn, Fd[2] :|: Bd[4] :|: CUn] = 3.asInstanceOf
  val (_ , t4) = t3.action(Reals[1](3))
  val (_ , t5) = t4.action(Reals[4](4))
  val t6 = t5.action(Reals.empty)
}

sealed trait MorC[A <: Corn, B <: Corn](){
  //inline def runner : RunnerType[A,B]
  //transparent inline def run1step = ${run1stepImpl[A,B]('runner)}
  // def action(input : Input[A,B]) : UnitaryProd[Output[A,B], Remain[A,B]]
  def action(input : Input[A,B]) : RunnerResult[A,B]

}

object MorC{
  type actionT[A<:Corn, B<:Corn] = Input[A,B] => RunnerResult[A,B]

  type Input[A<:Corn, B<:Corn] = (A,B) match{
    case (a :|: as, b :|: bs) => (a, b) match{
      case (Fd[n], Fd[m]) => Reals[n]
      case (Bd[n], Bd[m]) => Reals[m]
      case _ => Nothing
    }
    case (CUn,CUn) => Reals[0]
    case _ => Nothing
  }
  type Output[A<:Corn, B<:Corn] = (A,B) match{
    case (a :|: as, b :|: bs) => (a, b) match{
      case (Fd[n], Fd[m]) => Reals[m]
      case (Bd[n], Bd[m]) => Reals[n]
      case _ => Nothing
    }
    case (CUn,CUn) => Reals[0]
    case _ => Nothing
  }
  type RunnerResult[A<:Corn, B<:Corn] = (A, B) match{
    case (a :|: as, b :|: bs) => (Output[A,B], MorC[as, bs])
    case (CUn, CUn) => Output[CUn,CUn]
    case _ => Nothing
  }
  // type Remain[A<:Corn, B<:Corn] = (A, B) match{
  //   case (a :|: as, b :|: bs) => (as, bs) match {
  //     case (a2 :|: as2, b2 :|: bs2) => MorC[a2 :|: as2, b2 :|: bs2]
  //     case (CUn, CUn) => Unit
  //   }
  //   case _ => Unit
  // }
  // inline def run1step[A <: Dire, B<:Dire, LA <: Corn, LB <: Corn](mor :RunnerType[A :|: LA, B :|: LB], input : FirstInputType[A,B]) : (FirstOutputType[A,B], RunnerType[LA, LB]) = ${run1stepImpl[A,B,LA,LB]('mor,'input)}
  // def run1step[A <: Dire, B<:Dire, LA <: Corn, LB <: Corn](mor :RunnerType[A :|: LA, B :|: LB], input : FirstInputType[A,B]) : (FirstOutputType[A,B], RunnerType[LA, LB]) = {
  //   mor match {
  //     case mor if mor.isInstanceOf[Function1[_, _]] =>
  //       mor.asInstanceOf[FirstInputType[A,B] => (FirstOutputType[A,B], RunnerType[LA, LB])](input)
  //   }
  // }
}

case class MorFd[A <: Int : toI, B <: Int : toI](f: Reals[A] => Reals[B]) extends MorC[Fd[A] :|: CUn, Fd[B] :|: CUn]{
  override def action(input : Reals[A]) : Reals[B] = f(input)
}

case class MorBd[A <: Int : toI, B <: Int : toI](f: Reals[A] => Reals[B]) extends MorC[Bd[B] :|: CUn, Bd[A] :|: CUn]{
  override def action(input : Reals[A]) : Reals[B] = f(input)
}

case class CounitC[A <: Int : toI]() extends MorC[Fd[A] :|: Bd[A] :|: CUn, Fd[0] :|: Bd[0] :|: CUn]{
  override def action(input1 : Reals[A]) = {
    (Reals.empty, new MorC[Bd[A] :|: CUn, Bd[0] :|: CUn] {
      override def action(input2: Reals[0]): Reals[A] = input1
    })
  }
}

case class UnitC[A <: Int : toI]() extends MorC[Bd[0] :|: Fd[0] :|: CUn, Bd[A] :|: Fd[A] :|: CUn]{
  override def action(input1 : Reals[A]) = {
    (Reals.empty, new MorC[Fd[0] :|: CUn, Fd[A] :|: CUn] {
      override def action(input2: Reals[0]): Reals[A] = input1
    })
  }
}

// case class >>[A <: Corn, B <: Corn, C <: Corn](val mor1: MorC[A, B], val mor2: MorC[B, C]) extends MorC[A, C] {
//   override def action(input: Input[A, C]): UnitaryProd[Output[A, C], Remain[A, C]] = {
//     // type typecheckFd[n <:Int, m<:Int, l<:Int] = (MorC[Fd[n] :|: _, Fd[m] :|: _], MorC[Fd[m] :|: _, Fd[l] :|: _], Reals[n])
//     (mor1, mor2, input) match {
//       case (m1, m2, i) : (MorC[Fd[n1] :|: as1, Fd[m1] :|: bs1], MorC[Fd[m2] :|: as2, Fd[l] :|: bs2], Reals[n2]) => {
//         val result = m1.action(i.asInstanceOf[Reals[n1]])
//       }
//       case _ => throw new Exception
//     }
//     4.asInstanceOf
//   }
// }

// case class >>[A <: Corn, B <: Corn, C <: Corn](val mor1 : MorC[A,B], val mor2 : MorC[B,C]) extends MorC[A,C]{
//   override inline def action(input: Input[A, C]): UnitaryProd[Output[A, C], Remain[A, C]] = ${compActionImpl[A,B,C]('{mor1.action}, '{mor2.action}, 'input)}
// }


  //{
//     mor1 match{
//       case m1 : MorC[Fd[n1] :|: _, Fd[m1] :|: _] => mor2 match{
//         case m2 : MorC[Fd[n2] :|: _, Fd[m2] :|: _] => input match{
//           case i : Reals[n3] => {
//             val result1 = m1.action(i.asInstanceOf[Reals[n1]])
//             if (result1.isInstanceOf[Tuple]){
//               val (i2, remain) = result1.asInstanceOf[(Reals[n2], ?)]
//             }
//           }
//         }
//       }
//     }
//     5.asInstanceOf
//   }
// }