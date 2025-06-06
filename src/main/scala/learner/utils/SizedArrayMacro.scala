package learner.utils

import scala.quoted.*

def applyImpl[N <: Int : Type, T : Type](using Quotes)(array : Expr[SizedArray[N,T]], i : Expr[Int]): Expr[T] ={
  import quotes.reflect.*

  val ival = i.valueOrAbort
  val length : Expr[toI[N]] = summonM[toI[N]]
  val lengthval = '{${length}.v}
  0.asInstanceOf
}