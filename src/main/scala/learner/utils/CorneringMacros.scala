package learner.utils

import scala.quoted.*

inline def compRunner[A <: Corn, B <: Corn, C <: Corn](inline mor1 : MorC[A,B], inline mor2 : MorC[B,C]) : RunnerType[A,C] = ${compRunnerImpl('mor1, 'mor2)}
def compRunnerImpl[A <: Corn : Type, B <: Corn : Type, C <: Corn : Type](using Quotes)(mor1 : Expr[MorC[A,B]], mor2 : Expr[MorC[B,C]]) : Expr[RunnerType[A,C]] = {
  import quotes.reflect.*
  // val listA = corn2List(TypeRepr.of[A])
  // val listB = corn2List(TypeRepr.of[B])
  // val listC = corn2List(TypeRepr.of[C])
  (Type.of[A], Type.of[B], Type.of[C]) match {
    case ('[headA :|: tailA], '[headB :|: tailB], '[headC :|: tailC]) =>
      val runner = compRunnerImpl()
    case ('[CUn], '[CUn], '[CUn]) => '{(x: Reals[0]) => x}
  }
  4.asInstanceOf
}

def corn2List(using Quotes)(t : quotes.reflect.TypeRepr): List[quotes.reflect.TypeRepr] ={
  import quotes.reflect.*
  if (t.typeSymbol == TypeRepr.of[CUn].typeSymbol){
    List.empty
  }else if(t.typeSymbol == TypeRepr.of[:|:]){
    val elem = t.typeArgs(0)
    val res = t.typeArgs(1)
    (elem :: corn2List(res))
  }else{
    report.errorAndAbort("error")
  }
}