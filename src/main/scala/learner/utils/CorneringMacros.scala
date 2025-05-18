package learner.utils

import scala.quoted.*
import learner.utils.MorC.Input
import learner.utils.MorC.Output
import learner.utils.MorC.actionT
import learner.utils.MorC.RunnerResult

// def combines[m<:Int, remA <: Corn, remB<:Corn, remC<:Corn, A<:Corn,C<:Corn](input: Input[A,C], f1 : Input[A,C] => (Reals[m], MorC[remA, remB]), f2 : Reals[m] => (Output[A,C], MorC[remB, remC]), end: Boolean) = {
//   if(end){
//     val (y, remain1) = f1.apply(input)
//     val (z, remain2) = f2.apply(y)
//     z.asInstanceOf[RunnerResult[A,C]]
//   }else{
//     val (y, remain1) = f1.apply(input)
//     val (z, remain2) = f2.apply(y)
//     (z, MorC.>>(remain1, remain2)).asInstanceOf[RunnerResult[A,C]]
//   }
// }

// def cocombines[m<:Int, remA <: Corn, remB<:Corn, remC<:Corn, A<:Corn,C<:Corn](input: Input[A,C], f1 : Reals[m] => (Output[A,C] , MorC[remA, remB]), f2 : Input[A,C] => (Reals[m], MorC[remB, remC]), end: Boolean) = {
//   if(end){
//     val (y, remain2) = f2.apply(input)
//     val (z, remain1) = f1.apply(y)
//     z.asInstanceOf[RunnerResult[A,C]]
//   }else{
//     val (y, remain2) = f2.apply(input)
//     val (z, remain1) = f1.apply(y)
//     (z, MorC.>>(remain1, remain2)).asInstanceOf[RunnerResult[A,C]]
//   }
// }
def evType[A : Type](using Quotes): Type[?]={
  import quotes.reflect.*
  //TypeRepr.of[A].simplified.asType
  Type.of[A]
}
def tr(using Quotes)[A <: AnyKind : Type] = {
  import quotes.reflect.*
  TypeRepr.of[A]
}
def etr(using Quotes)[A <:AnyKind : Type] = {
  import quotes.reflect.*
  TypeRepr.of[A].simplified
}
// def tseq(using Quotes)[A<: AnyKind : Type, B<:AnyKind : Type] = {
//   import quotes.reflect.*
//   println(etr[A].typeSymbol.toString ++ " : " ++  etr[B].typeSymbol.toString())
//   etr[A].typeSymbol == etr[B].typeSymbol
// }
def tseq(using Quotes)(a : quotes.reflect.TypeRepr, b: quotes.reflect.TypeRepr) = {
  println(a.typeSymbol.toString ++ " : " ++ b.typeSymbol.toString)
  a.typeSymbol == b.typeSymbol
}
extension(using Quotes)(tr : quotes.reflect.TypeRepr){
  def first = tr.typeArgs(0)
  def second = tr.typeArgs(1)
}

// def isTypeAbstract(using Quotes)(tr : quotes.reflect.TypeRepr) : Boolean ={
//   if (tr.)
// }


def compActionImpl[A <: Corn : Type, B <: Corn : Type, C <: Corn : Type](using Quotes)
  (mor1 : Expr[actionT[A,B]], mor2 : Expr[actionT[B,C]]) : Expr[MorC[A, C]] ={
  import quotes.reflect.*
  val AhTr = etr[A].first
  val BhTr = etr[B].first
  val ChTr = etr[C].first
  val end = tseq(etr[B].second, etr[CUn])
  val trFd = etr[Fd]
  val trBd = etr[Bd]
  if (tseq(BhTr, trFd)){
    if(end){
      '{
        new MorC[A,C] {
        override def action = (input: Input[A, C]) => {
          val y = ${mor1}.apply(input.asInstanceOf)
          val z = ${mor2}.apply(y.asInstanceOf)
          z.asInstanceOf[RunnerResult[A,C]]}
        }
      }
    }else{
      '{
        new MorC[A,C] {
          override def action = (input: Input[A, C]) => {
            val (y, remain1) = ${mor1}.apply(input.asInstanceOf)
            val (z, remain2) = ${mor2}.apply(y.asInstanceOf)
            (z, MorC.>>(remain1.asInstanceOf, remain2.asInstanceOf)).asInstanceOf[RunnerResult[A,C]]
          }
        }
      }
    }
  }else if (tseq(BhTr, trBd)){
    if(end){
      '{
        new MorC[A,C] {
          override def action = (input: Input[A, C]) => {
            val y = ${mor2}.apply(input.asInstanceOf)
            val z = ${mor1}.apply(y.asInstanceOf)
            z.asInstanceOf[RunnerResult[A,C]]
          }
        }
      }
    }else{
      '{
        new MorC[A,C] {
          override def action = (input: Input[A, C]) => {
            val (y, remain2) = ${mor2}.apply(input.asInstanceOf)
            val (z, remain1) = ${mor1}.apply(y.asInstanceOf)
            (z, MorC.>>(remain1.asInstanceOf, remain2.asInstanceOf)).asInstanceOf[RunnerResult[A,C]]
          }
        }
      }
    }
  }else{
    report.errorAndAbort("error")
  }
  // println("-------------------------")
  // // println(TypeRepr.of[A].show)
  // // println(TypeRepr.of[B].show)
  // // println(TypeRepr.of[C].show)
  // // println(TypeRepr.of[RunnerResult[A,C]].simplified.show)
  // println(TypeRepr.of[Input[A,C]].simplified.show)
  // println(TypeRepr.of[actionT[A,B]].simplified.show)
  // println(TypeRepr.of[Input[A,C]].show)
  // println(TypeRepr.of[actionT[A,B]].show)


  // (evType[A], evType[B], evType[C]) match {
  //   case ('[ Fd[n] :|: remA], '[Fd[m] :|: remB], '[Fd[l] :|: remC]) => mor1 match{
  //     case '{ ${f1} : (Input[A,C] => (Reals[`m`], MorC[`remA`, `remB`]))} => mor2 match {
  //       case '{ ${f2} : (Reals[`m`] => (Output[A,C], MorC[`remB`, `remC`]))} => (evType[remA], evType[remB], evType[remC]) match {
  //         case (CUn, CUn, CUn) => '{combines[m,remA,remB,remC,A,C](${input},${f1},${f2},true)}
  //         case _ => '{combines[m,remA,remB,remC,A,C](${input},${f1},${f2},false)}
  //       }
  //       case _ => report.error("Fd types of f1 and f2 not match"); return '{0.asInstanceOf}
  //     }
  //     case _ => report.error("Fd type of f1 and input type not match"); return '{0.asInstanceOf}
  //   }

  //   case ('[ Bd[n] :|: remA], '[Bd[m] :|: remB], '[Bd[l] :|: remC]) => mor1 match{
  //     case '{ ${f1} : (Reals[`m`] => (Output[A,C], MorC[`remA`, `remB`]))} => mor2 match {
  //       case '{ ${f2} : (Input[A,C] => (Reals[`m`], MorC[`remB`, `remC`]))} => (evType[remA], evType[remB], evType[remC]) match {
  //         case (CUn, CUn, CUn) => '{cocombines[m,remA,remB,remC,A,C](${input},${f1},${f2},true)}
  //         case _ => '{cocombines[m,remA,remB,remC,A,C](${input},${f1},${f2},false)}
  //       }
  //       case _ => report.info("Bd types of f1 and f2 not match"); return '{0.asInstanceOf}
  //     }
  //     case _ => report.info("Fd type of f1 and input type not match"); return '{0.asInstanceOf}
  //   }    
  //   case _ => report.info("B not match"); return '{0.asInstanceOf}
  // } 
}