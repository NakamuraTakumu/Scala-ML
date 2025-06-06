package learner.utils

import scala.quoted.*

def Int2IdxImpl[N <: Int : Type](using Quotes)(i: Expr[Int]): Expr[Idx[N]] = {
  import quotes.reflect.*
  val toi = summonM[toI[N]]
  //val constant:Expr[Int] = '{${toi}.v}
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

// trait IsIndex[N <: Int, Length <: Int]

// inline given[N <: Int, Length <: Int]: IsIndex[N,Length] = ${IsIndexImpl[N,Length]}

// def IsIndexImpl[N <:Int : Type, Length <: Int : Type](using Quotes) : Expr[IsIndex[N,Length]] = {
//   val n = summonM[toI[N]]
//   val length = summonM[toI[Length]]
  
//   4.asInstanceOf
// }

// def Int2IdxImpl[N <: Int : Type](using Quotes) : Expr[Conversion[Int, Idx[N]]] = {
//   import quotes.reflect.*

//   val toi = summonM[toI[N]]
//   val constant = '{${toi}.v}
//   '{
//     new Conversion[Int, Idx[N]] {
//        override def apply(x: Int): Idx[N] = ${applyImpl[N]('{x}, constant, toi)}
        
//       //{
//       //   if (${constant} > x && x >= 0) {
//       //     Idx.apply(x)(using ${toi})
//       //   } else{
//       //     //compiletime.error("out of range")
//       //     ${report.errorAndAbort("out of range")}
//       //   } 
//       // }
//     }
//   }
// }

// def applyImpl[N <: Int : Type](using Quotes)(x: Expr[Int], constant : Expr[Int], toi: Expr[toI[N]]): Expr[Idx[N]] = {
//   import quotes.reflect.*
//   if (constant.valueOrAbort > x.valueOrAbort && x.valueOrAbort >= 0) {
//     '{Idx.apply(${x})(using ${toi})}
//   } else{
//     report.errorAndAbort("out of range")
//   } 
// }


