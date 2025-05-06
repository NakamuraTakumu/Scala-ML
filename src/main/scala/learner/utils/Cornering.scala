package learner.utils

class Cornering {

}

sealed trait Corn
case class :|:[EL <: Dire, HL <: Corn]() extends Corn
case class CUn() extends Corn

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

}

sealed trait MorC[A <: Corn, B <: Corn](){
  inline def runner : RunnerType[A,B]
}

case class MorFd[A <: Int : toI, B <: Int : toI](f: Reals[A] => Reals[B]) extends MorC[CS[Fd[A]], CS[Fd[B]]]{
  override inline def runner: RunnerType[CS[Fd[A]], CS[Fd[B]]] = f
}

case class MorBd[A <: Int : toI, B <: Int : toI](f: Reals[A] => Reals[B]) extends MorC[CS[Bd[B]], CS[Bd[A]]]{
  override inline def runner: RunnerType[CS[Bd[B]], CS[Bd[A]]] = f
}

case class CounitC[A <: Int : toI]() extends MorC[Fd[A] :|: CS[Bd[A]], Fd[0] :|: CS[Bd[0]]]{
  override inline def runner = x => (Reals.empty, _ => x)
}

case class UnitC[A <: Int : toI]() extends MorC[Bd[0] :|: CS[Fd[0]], Bd[A] :|: CS[Fd[A]]]{
  override inline def runner = x => (Reals.empty, _ => x)
}

case class >>[A <: Corn, B <: Corn, C <: Corn](val mor1 : MorC[A,B], val mor2 : MorC[B,C]) extends MorC[A,C]{
  override inline def runner: RunnerType[A, C] = compRunner[A, B, C](mor1, mor2)
}