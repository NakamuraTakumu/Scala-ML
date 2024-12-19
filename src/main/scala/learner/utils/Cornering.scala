package learner.utils

class Cornering {

}

sealed class Corn

case class ::[HL <: Corn, SO]() extends Corn

case class CU() extends Corn

type SO = (? <: Dire, ? <: Int)

type CS[D <: Dire, N <: Int] = CU :: (D, N)

type test = CS[Fd, 10] :: (Bd, 10)

sealed trait MorC[A <: Corn, B <: Corn]()

case class MorFd[A <: Int : toI, B <: Int : toI](f: Reals[A] => Reals[B]) extends MorC[CS[Fd, A], CS[Fd, B]]

case class MorBd[A <: Int : toI, B <: Int : toI](f: Reals[A] => Reals[B]) extends MorC[CS[Bd, B], CS[Bd, A]]

case class CounitC[A <: Int : toI]() extends MorC[CS[Fd, A] :: (Bd, A), CU]

case class UnitC[A <: Int : toI]() extends MorC[CU, CS[Fd, A] :: (Bd, A)]

type Dire
type Fd <: Dire
type Bd <: Dire
