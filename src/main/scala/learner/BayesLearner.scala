package learner
import learner.lens.ParaLens
import learner.utils.MorC.actionT
import learner.utils.*
import learner.utils.given
import learner.BayesLearner.*


type Stoc[A<: Int, B<: Int] = Reals[B*A]
type <**>[A<: Int, B<: Int] = A * B

case class BayesLearner [P <:Int : toI, A<: Int : toI, B <: Int : toI](arch : Stoc[P*A,B]) extends ParaLens[P,A,B] {
  override def action: actionT[Fd[P + A] :|: Bd[P + A] :|: CUn, Fd[B] :|: Bd[B] :|: CUn] = (pa: Reals[P+A]) =>{
    val (p,a) = pa.split[P,A]
    val pa_join : Stoc[1, P <**> A] = join[P,A](p,a)
    //val pred: Reals[B] = BayesLearner.comp(pa_join,arch)
    val (pred, inv) = bayesianInv(pa_join, arch)
    (pred, new MorC[Bd[P + A] :|: CUn, Bd[B] :|: CUn]{
      override def action: actionT[Bd[P + A] :|: CUn, Bd[B] :|: CUn] = (b : Reals[B]) =>{
        val observation:Stoc[1,B] = b
        val posterior = comp[1,B,P <**> A](b, inv)
        val posterior_p = comp(posterior, marginalL[P,A])
        val posterior_a = comp(posterior, marginalR[P,A])
        posterior_p ++ posterior_a
      }
    })
  }
}

object BayesLearner{
  
  // components of category Stoch
  // create the stochastic process from a deterministic function from [a] to [b]
  def StocfromFunc[A <: Int : toI, B <: Int : toI](f : Idx[A] => Idx[B]): Stoc[A,B] = SizedArray.create[B, Reals[A]](ib => Reals.create[A](ia => {
    if (f.apply(ia) == ib) 1 else 0
  })).flatten[A, Double]

  def cord2Ind[A <: Int : toI, B <: Int : toI](ia : Idx[A], ib : Idx[B]) : Idx[A*B] = Idx.cord2Idx[A,B](ia, ib)

  def ind2Cord[A <: Int : toI, B <: Int : toI](iab : Idx[A*B]) : (Idx[A], Idx[B]) = Idx.idx2Cord[A,B](iab)

  // identity morphisms
  def id[A<:Int : toI]:Stoc[A,A] = StocfromFunc(x => x)

  
  // composition of morphisms
  def comp[A <: Int : toI, B <: Int : toI, C <: Int : toI](f : Stoc[A,B], g : Stoc[B,C]) : Stoc[A,C] ={
    SizedArray.create[C, Reals[A]](ic => Reals.create[A](ia => Reals.create[B](ib => {f(cord2Ind[B,A](ib,ia)) * g(cord2Ind[C,B](ic,ib))}).sum)).flatten
  }
  
  // monoidal product of morphisms
  def monprod[A <: Int : toI, B <: Int : toI, C <: Int : toI, D <: Int : toI](f : Stoc[A,B], g : Stoc[C,D]) : Stoc[A <**> C, B <**> D] ={
    SizedArray.create[B, Reals[D*A*C]](ib => SizedArray.create[D, Reals[A*C]](id => SizedArray.create[A,Reals[C]](ia => Reals.create[C](ic => {
      f(cord2Ind[B,A](ib, ia)) * g(cord2Ind[D,C](id, ic))
    })).flatten).flatten[A*C, Double]).flatten[D*A*C, Double]
  }

  // disintegration, which is depend on implementation of markov category
  def disintegration[A<:Int:toI,B<:Int:toI](joint : Stoc[1, A <**> B]): (Stoc[1,B], Stoc[B,A]) ={
    val marginalized = comp(joint, marginalR[A,B])
    (marginalized, SizedArray.create[A, Reals[B]](ia => Reals.create(ib => joint(cord2Ind[A,B](ia,ib)) * marginalized(ib))).flatten)
  }

  // utility functions consists of category Stoch components

  def join[A <: Int:toI, B<:Int:toI](a : Reals[A], b: Reals[B]):Stoc[1, A <**> B] = {
    monprod[1,A,1,B](a, b)
  }

  def integration[A<:Int: toI, B<:Int :toI](prior : Stoc[1,A], likelihood : Stoc[A,B]) : Stoc[1, A <**> B] = comp(comp(prior,copy[A]),monprod(id[A], likelihood))
 
  //def cord[A <: Int : toI, B <: Int : toI](ab:Stoc[1, A <**> B], ia : Int, ib : Int) = ab(Matrix.cordToIndex[A,B](ia, ib))

  def discard[A<:Int:toI] : Stoc[A, 1] = StocfromFunc(_ => Idx(0)) //Reals.create(_ => 1)

  def marginalL[A <: Int: toI, B <: Int : toI] : Stoc[A <**> B, A] = monprod(id[A], discard[B])

  def marginalR[A <: Int: toI, B <: Int : toI] : Stoc[A <**> B, B] = monprod(discard[A], id[B])

  def copy[A <: Int: toI]: Stoc[A, A <**> A] = StocfromFunc(x => cord2Ind(x,x))

  def bayesianInv[A<:Int: toI, B<:Int :toI](prior : Stoc[1,A], likelihood : Stoc[A,B]) : (Stoc[1,B], Stoc[B,A]) = disintegration(integration(prior,likelihood))
}