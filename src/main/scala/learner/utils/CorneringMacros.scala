package learner.utils

import scala.quoted.*
import learner.utils.MorC.Input
import learner.utils.MorC.Output
import learner.utils.MorC.actionT
import learner.utils.MorC.RunnerResult
import learner.utils.MorC.Laminate
import learner.utils.MorC.Remain

def evType[A : Type](using Quotes): Type[?]={
  import quotes.reflect.*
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

def tseq(using Quotes)(a : quotes.reflect.TypeRepr, b: quotes.reflect.TypeRepr) = {
  a.typeSymbol == b.typeSymbol
}
extension(using Quotes)(tr : quotes.reflect.TypeRepr){
  def first = tr.typeArgs(0)
  def second = tr.typeArgs(1)
}

def summonM[T: Type](using Quotes): Expr[T] = {
  import quotes.reflect.*

  Implicits.search(etr[T]) match {
    case success: ImplicitSearchSuccess => success.tree.asExpr.asExprOf[T]
    case failure: ImplicitSearchFailure =>{
      report.errorAndAbort(s"Implicit not found: ${etr[T].show}, reason: ${failure.explanation}")
    }
  }
}

def laminateActionImpl[A <: Corn : Type, B <: Corn : Type, C <: Corn : Type, D <: Corn : Type](using Quotes)
  (mor1 : Expr[actionT[A,B]], mor2 : Expr[actionT[C,D]]) : Expr[MorC[Laminate[A,C], Laminate[B,D]]] ={
  import quotes.reflect.*
  val AhTr = etr[A].first
  val BhTr = etr[B].first
  val ChTr = etr[C].first
  val DhTr = etr[D].first

  type IntA = IntFromDire[CHead[A]]
  type IntB = IntFromDire[CHead[B]]
  type IntC = IntFromDire[CHead[C]]
  type IntD = IntFromDire[CHead[D]]

  val toIA = summonM[toI[IntA]]
  val toIB = summonM[toI[IntB]]
  val toIC = summonM[toI[IntC]]
  val toID = summonM[toI[IntD]]

  val AChTr = etr[Laminate[A,C]].first
  val BDhTr = etr[Laminate[B,D]].first
  val end = tseq(etr[Laminate[A,C]].second, etr[CUn])
  val trFd = etr[Fd]
  val trBd = etr[Bd]

  if (tseq(AChTr, trFd)){
    if (end){
      '{
        new MorC[Laminate[A,C], Laminate[B,D]] {
          override def action: actionT[Laminate[A,C], Laminate[B,D]] = (x : Input[Laminate[A,C], Laminate[B,D]]) => {
            val (a, c) = x.asInstanceOf[Reals[IntA + IntC]].split[IntA,IntC](using ${toIA}, ${toIC})
            val b = ${mor1}.apply(a.asInstanceOf)
            val d = ${mor2}.apply(c.asInstanceOf)
            (b.asInstanceOf[Reals[IntB]].++(d.asInstanceOf[Reals[IntD]])(using ${toID})).asInstanceOf[RunnerResult[Laminate[A,C], Laminate[B,D]]]
          }
        }
      }
    }else {
            '{
        new MorC[Laminate[A,C], Laminate[B,D]] {
          override def action: actionT[Laminate[A,C], Laminate[B,D]] = (x : Input[Laminate[A,C], Laminate[B,D]]) => {
            type ARem = CTail[A]
            type BRem = CTail[B]
            type CRem = CTail[C]
            type DRem = CTail[D]
            val (a, c) = x.asInstanceOf[Reals[IntA + IntC]].split[IntA,IntC](using ${toIA},${toIC})
            val (b, remain) = ${mor1}.apply(a.asInstanceOf[Input[A,B]]).asInstanceOf[(Reals[IntB],MorC[ARem,BRem])]
            val (d, remain2) = ${mor2}.apply(c.asInstanceOf[Input[C,D]]).asInstanceOf[(Reals[IntD],MorC[CRem,DRem])]
            (b.asInstanceOf[Reals[IntB]].++(d.asInstanceOf[Reals[IntD]])(using ${toID}), 
              MorC.laminate[ARem, BRem, CRem, DRem](remain.asInstanceOf[MorC[ARem,BRem]], remain2.asInstanceOf[MorC[CRem,DRem]])
            ).asInstanceOf[RunnerResult[Laminate[A,C], Laminate[B,D]]]
          }
        }
      }
    }
  }else if (tseq(AChTr, trBd)){

    if (end){
      '{
        new MorC[Laminate[A,C], Laminate[B,D]] {
          override def action: actionT[Laminate[A,C], Laminate[B,D]] = (x : Input[Laminate[A,C], Laminate[B,D]]) => {
            val (b, d) = x.asInstanceOf[Reals[IntB + IntD]].split[IntB,IntD](using ${toIB}, ${toID})
            val a = ${mor1}.apply(b.asInstanceOf)
            val c = ${mor2}.apply(d.asInstanceOf)
            (a.asInstanceOf[Reals[IntA]].++(c.asInstanceOf[Reals[IntC]])(using ${toIC})).asInstanceOf[RunnerResult[Laminate[A,C], Laminate[B,D]]]
          }
        }
      }
    }else {
            '{
        new MorC[Laminate[A,C], Laminate[B,D]] {
          override def action: actionT[Laminate[A,C], Laminate[B,D]] = (x : Input[Laminate[A,C], Laminate[B,D]]) => {
            type ARem = CTail[A]
            type BRem = CTail[B]
            type CRem = CTail[C]
            type DRem = CTail[D]
            val (b, d) = x.asInstanceOf[Reals[IntB + IntD]].split[IntB,IntD](using ${toIB}, ${toID})
            val (a, remain) = ${mor1}.apply(b.asInstanceOf[Input[A,B]]).asInstanceOf[(Reals[IntB],MorC[ARem,BRem])]
            val (c, remain2) = ${mor2}.apply(d.asInstanceOf[Input[C,D]]).asInstanceOf[(Reals[IntD],MorC[CRem,DRem])]
            (a.asInstanceOf[Reals[IntB]].++( c.asInstanceOf[Reals[IntD]])(using ${toID}), 
              MorC.laminate[ARem, BRem, CRem, DRem](remain.asInstanceOf[MorC[ARem,BRem]], remain2.asInstanceOf[MorC[CRem,DRem]])
            ).asInstanceOf[RunnerResult[Laminate[A,C], Laminate[B,D]]]
          }
        }
      }
    }
  }else{
    report.errorAndAbort("error",mor1)
  }
}

def compActionImpl[A <: Corn : Type, B <: Corn : Type, C <: Corn : Type](using Quotes)
  (mor1 : Expr[actionT[A,B]], mor2 : Expr[actionT[B,C]]) : Expr[MorC[A, C]] ={
  import quotes.reflect.*
  if (tseq(etr[A], etr[Corn])) {println(mor1.asTerm.pos);report.throwError(etr[A].show ++ " is abstract")}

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
          val y = ${mor1}.apply(input.asInstanceOf[Input[A,B]])
          val z = ${mor2}.apply(y.asInstanceOf[Input[B,C]])
          z.asInstanceOf[RunnerResult[A,C]]}
        }
      }
    }else{
      '{
        new MorC[A,C] {
          override def action = (input: Input[A, C]) => {
            val (y, remain1) = ${mor1}.apply(input.asInstanceOf[Input[A,B]]).asInstanceOf[(Input[B,C],MorC[ARem, BRem])]
            val (z, remain2) = ${mor2}.apply(y.asInstanceOf[Input[B,C]]).asInstanceOf[(Output[B,C], MorC[BRem, CRem])]
            type ARem = CTail[A]
            type BRem = CTail[B]
            type CRem = CTail[C]
            (z, MorC.comp(remain1.asInstanceOf[MorC[ARem, BRem]], remain2.asInstanceOf[MorC[BRem,CRem]])).asInstanceOf[RunnerResult[A,C]]
          }
        }
      }
    }
  }else if (tseq(BhTr, trBd)){
    if(end){
      '{
        new MorC[A,C] {
          override def action = (input: Input[A, C]) => {
            val y = ${mor2}.apply(input.asInstanceOf[Input[B,C]])
            val z = ${mor1}.apply(y.asInstanceOf[Input[A,B]])
            z.asInstanceOf[RunnerResult[A,C]]
          }
        }
      }
    }else{
      '{
        new MorC[A,C] {
          override def action = (input: Input[A, C]) => {
            val (y, remain2) = ${mor2}.apply(input.asInstanceOf[Input[B,C]]).asInstanceOf[(Input[A,B],MorC[BRem, CRem])]
            val (z, remain1) = ${mor1}.apply(y.asInstanceOf[Input[A,B]]).asInstanceOf[(Output[B,C],MorC[ARem, BRem])]
            type ARem = CTail[A]
            type BRem = CTail[B]
            type CRem = CTail[C]
            (z, MorC.comp(remain1.asInstanceOf[MorC[ARem, BRem]], remain2.asInstanceOf[MorC[BRem, CRem]])).asInstanceOf[RunnerResult[A,C]]
          }
        }
      }
    }
  }else{
    report.errorAndAbort("error")
  }
}