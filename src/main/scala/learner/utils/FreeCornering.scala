package learner.utils

import learner.utils.FreeCornering.compFreeCornering

trait FreeCornering[A <: Corn, B <: Corn]{
  type Araw <: Corn
  type Braw <: Corn
  val msl : MSLens[Araw, Braw]
}
object FreeCornering{
  transparent inline def compFreeCornering[A <: Corn, B1 <: Corn, B2 <: Corn, C <: Corn](msl1 : MSLens[A,B1], msl2 : MSLens[B2, C]) = ${FreeCorneringMacro.compFreeCorneringImpl[A,B1,B2, C]('msl1, 'msl2)}
}

object testFC extends App{
  val t = IdFd[3]()
  val u = IdFd[0]()
  val test1 = t <*> u
  val test2 = u <*> t
  val test12 = compFreeCornering(test1,test2)
  // type u = Fd[0]
  // type d = Bd[4]
  // type test1 = u <*> (d <*> (u <*> d))
  // type test2 = d <*> (d <*> (u <*> u))
  // val testtype = test[test1, test1, test2, test2]
}

transparent inline def test[A<:Corn, B1<:Corn, B2<:Corn, C<:Corn] = ${FreeCorneringMacro.testTypeFunc[A,B1,B2, C]}

trait FreeCornEqual[A <: Corn, B <: Corn]{}
// inline given [A<:Corn, B<:Corn]: FreeCornEqual[A,B] = ${FreeCorneringMacro.typesEqualImpl[A,B]}
object FreeCornEqual{
  def instance[A<:Corn,B<:Corn]= new FreeCornEqual[A,B] {}
  def test [A<:Corn, B<:Corn, N <:Int, M<:Int]={
    //summon[FreeCornEqual[Fd[N] <*> Fd[M], Fd[N + M]]]
    // summon[FreeCornEqual[Fd[0] <*> A, A]]
    // summon[FreeCornEqual[Fd[0] <*> Fd[0], Fd[0]]]
    // summon[FreeCornEqual[Bd[0] <*> Fd[0], Fd[0]]]
    // summon[FreeCornEqual[Bd[0] <*> Fd[0], Bd[0]]]
    // summon[FreeCornEqual[Bd[4] <*> Fd[0], Bd[4]]]

  }
}