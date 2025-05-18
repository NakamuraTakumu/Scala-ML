package learner.utils

import scala.quoted.*
import learner.utils.MorC.Input
import learner.utils.MorC.Output
import learner.utils.MorC.actionT
import learner.utils.MorC.RunnerResult


def compActionImpl[A <: Corn : Type, B <: Corn : Type, C <: Corn : Type](using Quotes)
  (mor1 : Expr[actionT[A,B]], mor2 : Expr[actionT[B,C]], input : Expr[Input[A,C]]) : Expr[RunnerResult[A, C]] ={

  import quotes.reflect.*
  (Type.of[A], Type.of[B], Type.of[C]) match {
    case ('[ Fd[n] :|: _], '[Fd[m] :|: _], '[Fd[l] :|: _]) => mor1 match{
      case '{ 
      ${f1} : (Reals[`n`] => (Reals[`m`], _))} => mor2 match {
        case '{ ${f2} : (Reals[`m`] => (Reals[`l`], _))} => {
          '{(x : Reals[n]) => 
            val (y, remain1) = ${f1}.apply(x)
            val (z, remain2) = ${f2}.apply(y)
          }
        }
        case _ => 0
      }
    }
    case _ => 0
  } 
  4.asInstanceOf[Expr[RunnerResult[A, C]]]
}

// // inline def compRunner[A <: Corn, B <: Corn, C <: Corn](inline mor1 : MorC[A,B], inline mor2 : MorC[B,C]) : RunnerType[A,C] = ${compRunnerImpl('mor1, 'mor2)}
// def compRunnerImpl[A <: Corn : Type, B <: Corn : Type, C <: Corn : Type](using Quotes)(runner1 : Expr[RunnerType[A,B]], runner2: Expr[RunnerType[B,C]]) : Expr[RunnerType[A,C]] = {
//   import quotes.reflect.*
//   // val listA = corn2List(TypeRepr.of[A])
//   // val listB = corn2List(TypeRepr.of[B])
//   // val listC = corn2List(TypeRepr.of[C])
//   // (Type.of[A], Type.of[B], Type.of[C]) match {
//   //   case ('[headA :|: tailA], '[headB :|: tailB], '[headC :|: tailC]) =>
//   //     val runner = compRunnerImpl()
//   //   case ('[CUn], '[CUn], '[CUn]) => '{(x: Reals[0]) => x}
//   // }
//   runner1 match{
//     case '{ 
//       type n <: Int
//       type m <: Int
//       type l <: Int
//       ${f1} : (Fd[`n`] => (Fd[`m`], _))} => runner2 match {
//       case '{ ${f2} : (Fd[`m`] => (Fd[`l`], _))} => {
        
//       }
//     }
//     case '{
//       type n <: Int
//       type m <: Int
//       type l <: Int
//       ${f1} : (Bd[`n`] => (Bd[`m`], _))} => runner2 match {
//       case '{ ${f2} : (Bd[`m`] => (Bd[`l`], _))} => {
        
//       }
//     }
//   }
//   4.asInstanceOf
// }

// def run1stepImpl[A <: Dire : Type, B<:Dire:Type, LA <: Corn:Type, LB <: Corn:Type](using Quotes)(mor : Expr[RunnerType[A :|: LA, B :|: LB]], input : Expr[MorC.FirstInputType[A,B]]) : Expr[(MorC.FirstOutputType[A,B], RunnerType[LA, LB])] = {
//   mor match{
//     case '{(${ f }: FirstInputType[A,B] => (FirstOutputType[A,B], _))} =>'{ ${f}.apply(${input}) }
//   }
//   4.asInstanceOf
// }

// def corn2List(using Quotes)(t : quotes.reflect.TypeRepr): List[quotes.reflect.TypeRepr] ={
//   import quotes.reflect.*
//   if (t.typeSymbol == TypeRepr.of[CUn].typeSymbol){
//     List.empty
//   }else if(t.typeSymbol == TypeRepr.of[:|:]){
//     val elem = t.typeArgs(0)
//     val res = t.typeArgs(1)
//     (elem :: corn2List(res))
//   }else{
//     report.errorAndAbort("error")
//   }
// }