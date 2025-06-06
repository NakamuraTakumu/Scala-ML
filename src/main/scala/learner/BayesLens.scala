package learner
import learner.lens.ParaLens
import learner.utils.MorC.actionT
import learner.utils.*
import learner.utils.given
import learner.BayesLearner.*
import scala.util.Random
import learner.utils.SizedArray.create


type Stoc[A<: Int, B<: Int] = Reals[B*A]
type <**>[A<: Int, B<: Int] = A * B

class BayesLearner[P <:Int : toI, N<: Int : toI, M <: Int : toI](arch : Stoc[P*N,M], param : Reals[P]) extends BayesLens[P,N,M](arch) with Learner[P,N,M, BayesLearner[P,N,M]]{
  override def getParam : Reals[P] = param
  override def setParam(newparam : Reals[P]) : BayesLearner[P,N,M] = new BayesLearner(arch, newparam)
  override def initialize_param(random: Random): BayesLearner[P,N,M] = new BayesLearner(arch, Reals.create[P](_ => 1.0 / toI[P]))
  override def lossFunc : (Reals[M], Reals[M]) => Double = ((x, y) => 0)
}

case class BayesLens [P <:Int : toI, A<: Int : toI, B <: Int : toI](arch : Stoc[P*A,B]) extends ParaLens[P,A,B] {
  override def action: actionT[Fd[P + A] :|: Bd[P + A] :|: CUn, Fd[B] :|: Bd[B] :|: CUn] = (pa: Reals[P+A]) =>{
    val (p,a) = pa.split[P,A]
    val pa_join : Stoc[1, P <**> A] = join[P,A](p,a)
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

object TestBayes extends App{
  type P = 4
  type A = 5
  type B = 10
  val rnd = new Random(234523)
  val arch : Stoc[P <**> A, B] = StocfromFunc[P <**> A, B](x => {
    val (p, a) = Idx.idx2Cord(x)
    Idx[B]((p * a).int / 2)
  })
  val true_param:Stoc[1, P] = normalize(Reals[P](0,1,0,0))

  val learner = BayesLens(arch)
  var param: Stoc[1, P] = Reals.create[P](_ => 1.0 / toI[P])
  println(s"param : $param")
  Range(0, 10).foreach(_ =>{
    val input : Stoc[1, A] = normalize(Reals.create[A](_ => rnd.nextDouble()))
    val param_input : Stoc[1, P <**> A] = join[P,A](param, input)
    val param_true_input : Stoc[1, P <**> A] = join[P,A](true_param, input)

    val answer : Stoc[1, B] = comp(param_true_input, arch)
    val (pred, remain) = learner.action(param ++ input)
    val mod_param_input = remain.action(answer)
    val (mod_param, mod_input) = mod_param_input.split[P,A]
    param = mod_param
    println(s"param : $param")
  })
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
    val inv:Stoc[B,A] = SizedArray.create[A, Reals[B]](ia => Reals.create(ib => 
      joint(cord2Ind[A,B](ia,ib)) * marginalized(ib))
    ).flatten[B,Double]
    val inv_n: Stoc[B,A] = normalizeCond(inv)
    (marginalized, inv_n)
  }

  def normalize[A <: Int : toI] (a : Reals[A]) : Stoc[1,A] ={
    val sum = a.sum
    val sum_nonzero = if (sum == 0) Math.pow(10,-10) else sum
    a.map(x => x / sum_nonzero)
  }

  def normalizeCond[A <: Int : toI, B <: Int : toI] (a : Stoc[A,B]) : Stoc[A,B] ={
    val t : Reals[A*B] = a.transpose[B, A].divide[A,B].map(x => normalize(x)).flatten[B * 1, Double]
    t.transpose[A,B]
  }

  def isNormalized[A <: Int : toI](a : Stoc[1,A], abs : Double = 0.1) = {
    (1 - a.sum).abs <= abs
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