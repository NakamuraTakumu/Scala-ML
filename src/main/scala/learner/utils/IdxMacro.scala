package learner.utils

import scala.quoted.*
import learner.utils.MacroUtil.* 

def Int2IdxImpl[N <: Int : Type](using Quotes)(i: Expr[Int]): Expr[Idx[N]] = {
  import quotes.reflect.*
  val toi = summonM[toI[N]]
  val constant = getLiteralInt[N]
  if (constant > i.valueOrAbort && i.valueOrAbort >= 0) {
    '{Idx.apply(${i})(using ${toi})}
  } else{
    report.errorAndAbort("out of range")
  } 
}

def getLiteralInt[N <: Int : Type](using Quotes) :Int = {
  import quotes.reflect.*
  TypeRepr.of[N].simplified match {
    case ConstantType(IntConstant(i)) => i
    case _ => report.errorAndAbort(s"Not Int Literal Type: ${Type.show[N]}")
  }
}