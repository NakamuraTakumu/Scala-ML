package learner.utils
import scala.quoted.*
import learner.utils.*
import scala.collection.IndexedSeqView.Id
import learner.utils.MSLens.Concat
import learner.utils.MSLens.ActionT
import learner.utils.FreeCornering.MSL2FC

object FreeCorneringMacro{
  type I = Fd[0] | Bd[0]

  def compImpl[A <: Corn : Type, B <: Corn : Type, C <: Corn : Type, Araw <: Corn: Type, B1raw <:Corn :Type,B2raw <:Corn :Type,Craw <:Corn :Type](using Quotes)(fc1: Expr[FreeCornering[A,B]], fc2 : Expr[FreeCornering[B,C]])={
    val msl1 = '{(${fc1}.msl)}.asExprOf[MSLens[Araw, B1raw]]
    val msl2 = '{(${fc2}.msl)}.asExprOf[MSLens[B2raw, Craw]]
    val comped = compFreeCorneringImpl(msl1,msl2)
    comped match{
      case '{ $compmslt : MSLens[araw2, craw2]} => {
        val ULrmed = removeULsImlp(compmslt)
        ULrmed match{
          case '{$uLrmmslt : MSLens[araw3, craw3]} => '{MSL2FC[araw3, craw3] (${uLrmmslt})}
        }
      }
    }
  }

  def compRec[a <: Dire : Type, b <:Dire : Type, c<:Dire : Type, as <: Corn : Type, bs1 <: Corn : Type, bs2 <: Corn : Type, cs <: Corn : Type](using Quotes)(msl1 : Expr[MSLens[a <*> as, b <*> bs1]], msl2 : Expr[MSLens[b <*> bs2, c <*> cs]])
  : Expr[MSLens[? <: Corn, ? <: Corn]]
  ={
    import quotes.reflect.*
    val msl12 = '{(${msl1}, ${msl2})}
    msl12 match{
      case '{type m<:Int;($f : MSLens[Fd[n] <*> as, Fd[`m`] <*> bs1], $g : MSLens[Fd[`m`] <*> bs2, Fd[l] <*> cs])} => {
        val action = '{(x : Reals[n]) =>{
          val (rm, remain1) = ${f}.act(x)
          val (rl, remain2) = ${g}.act(rm)
          (rl, FreeCornering.compFreeCornering(remain1,remain2))
        }}
        val tpe = compFreeCorneringTypeFunc[Fd[n] <*> as, Fd[`m`] <*> bs1,Fd[`m`] <*> bs2, Fd[l] <*> cs]
        tpe match{
          case '[MSLens[tpea,tpeb]] => '{MSLens[tpea, tpeb](${action}.asInstanceOf[ActionT[tpea, tpeb]])}
        }
      }

      case '{type m<:Int;($f : MSLens[Bd[n] <*> as, Bd[`m`] <*> bs1], $g : MSLens[Bd[`m`] <*> bs2, Bd[l] <*> cs])} => {
        val action = '{(x : Reals[l]) =>{
          val (rm, remain2) = ${g}.act(x)
          val (rn, remain1) = ${f}.act(rm)
          (rn, FreeCornering.compFreeCornering(remain1,remain2))
        }}
        val tpe = compFreeCorneringTypeFunc[Fd[n] <*> as, Fd[`m`] <*> bs1,Fd[`m`] <*> bs2, Fd[l] <*> cs]
        tpe match{
          case '[MSLens[tpea,tpeb]] => '{MSLens[tpea, tpeb](${action}.asInstanceOf[ActionT[tpea, tpeb]])}
        }
      }
    }
  }

  def preInsertUL[A<:Corn : Type, B<:Corn : Type, i <: I : Type](using Quotes)(msl : Expr[MSLens[A, B]]) : Expr[MSLens[i <*> A, i <*> B]]={
    Type.of[i] match{
      case '[Fd[0]] => '{IdFd[0]() <*> ${msl}}.asExprOf[MSLens[i <*> A, i <*> B]]
      case '[Bd[0]] => '{IdBd[0]() <*> ${msl}}.asExprOf[MSLens[i <*> A, i <*> B]]
    }
  }

  def postInsertULs[A <: Dire : Type, B <: Dire : Type, is <: Corn : Type](using Quotes)(msl : Expr[MSLens[A, B]]): Expr[MSLens[A <*> is, B <*> is]]={
    val output = Type.of[is] match{
      case '[Fd[0]] => '{${msl} <*> IdFd[0]()}
      case '[Bd[0]] => '{${msl} <*> IdBd[0]()}
      case '[Fd[0] <*> i] => '{${postInsertULs[A,B, i](msl)} <*> IdFd[0]()}
      case '[Bd[0] <*> i] => '{${postInsertULs[A,B, i](msl)} <*> IdBd[0]()}
    }
    output.asExprOf[MSLens[A <*> is, B <*> is]]
  }

  def testTypeFunc[A<:Corn:Type, B1<:Corn:Type, B2 <:Corn:Type, C <: Corn:Type](using Quotes)={
    import quotes.reflect.*

    val t = compFreeCorneringTypeFunc[A,B1,B2,C]

    t match{
      case '[tpe] => report.info(TypeRepr.of[tpe].show); '{{}.asInstanceOf[tpe]}
    }
  }

  def compFreeCorneringTypeFunc[A <: Corn : Type, B1 <: Corn : Type, B2 <: Corn : Type, C <: Corn : Type](using Quotes): Type[?] ={
    import quotes.reflect.*
    (Type.of[(A, B1, B2, C)]) match{
      //skip with i
      case '[type i <: I;(a <*> as, `i` <*> bs1, `i` <*> bs2, c <*> cs)] => {
        compFreeCorneringTypeFunc[as, bs1, bs2, cs] match {
          case '[MSLens[as2, cs2]] => Type.of[MSLens[a <*> as2, c <*> cs2]]
        }
      }

      // pre-insert i to right
      case '[type i <: I;(a <*> as, `i` <*> bs1, B2, C)] =>{
        compFreeCorneringTypeFunc[as, bs1, B2, C] match {
          case '[MSLens[as2, cs2]] => Type.of[MSLens[a <*> as2, i <*> cs2]]
        }
      }

      // pre-insert i to left
      case '[type i <: I;(A, B1, `i` <*> bs2, c <*> cs)] =>{
        compFreeCorneringTypeFunc[A, B1, bs2, cs] match {
          case '[MSLens[as2, cs2]] => Type.of[MSLens[i <*> as2, c <*> cs2]]
        }
      }

      // skip insert with same Dires
      case '[type b <: Dire; (a <*> as, `b` <*> bs1, `b` <*> bs2, c <*> cs)] =>{
        compFreeCorneringTypeFunc[as, bs1, bs2, cs] match {
          case '[MSLens[as2, cs2]] => Type.of[MSLens[a <*> as2, c <*> cs2]]
        }
      }

      // post-insert i to right and finish
      case '[type b <: Dire; type c <: Dire; (a <*> as , `b` <*> is, `b`, `c`)] =>{
        Type.of[MSLens[a <*> as, c <*> is]]
      }

      // post-insert i to left and finish
      case '[type a <: Dire; type b <: Dire; (`a`, `b`,`b` <*> is, c <*> cs)] => {
        Type.of[MSLens[a <*> is, c <*> cs]]
      }

      // finish comp
      case '[type a <: Dire; type b <: Dire; type c <: Dire; (`a`, `b`,`b`, `c`)] => {
        Type.of[MSLens[a, c]]
      }

      case '[tpe] => report.errorAndAbort(TypeRepr.of[tpe].show)
    }
  }

  def compFreeCorneringImpl[A <: Corn : Type, B1 <: Corn : Type, B2 <: Corn : Type, C <: Corn : Type](using Quotes)(msl1 : Expr[MSLens[A,B1]], msl2 : Expr[MSLens[B2, C]]) ={

    val msl12 = '{(${msl1}, ${msl2})}
    val tpe = compFreeCorneringTypeFunc[A, B1, B2, C]
    val out = msl12 match{

      //skip with i
      case '{type i <: I;($f : MSLens[a <*> as, `i` <*> bs1], $g : MSLens[`i` <*> bs2, c <*> cs])} 
        => compRec[a,i,c,as,bs1,bs2,cs](f,g)

      // pre-insert i to right
      case '{type i <: I;($f : MSLens[a <*> as, `i` <*> bs1], $g : MSLens[B2, C])} 
        => compRec(f, preInsertUL(g))
      
      // pre-insert i to left
      case '{type i <: I;($f : MSLens[A, B1], $g : MSLens[`i` <*> bs2, c <*> cs])} 
        => compRec(preInsertUL(f),g)

      // skip insert with same Dires
      case '{type b <: Dire; ($f : MSLens[a <*> as, `b` <*> bs1], $g : MSLens[`b` <*> bs2, c <*> cs])} 
        => compRec(f,g)
      
      // post-insert i to right and finish
      case '{type b <: Dire; type c <: Dire;($f : MSLens[a <*> as , `b` <*> is], $g: MSLens[`b`, `c`])} =>
        compRec(f, postInsertULs[b,c,is](g))

      // post-insert i to left and finish
      case '{type a <: Dire; type b <: Dire;($f : MSLens[`a`, `b`], $g: MSLens[`b` <*> is, c <*> cs])} =>
        compRec(postInsertULs[a,b,is](f), g)
      
      // finish comp
      case '{type a <: Dire; type b <: Dire; type c <: Dire; ($f : MSLens[`a`, `b`], $g : MSLens[`b`, `c`])} 
        => '{ ${f} >> ${g} }
      
      case _: Expr[?] => throw new Exception(s"${msl12.show}")
    }
    tpe match{
      case '[MSLens[a,c]] => out.asExprOf[MSLens[a,c]]
    }
  }

  // def removeULsTypeFunc[A <: Corn : Type, B <: Corn : Type](using Quotes): (Type[? <: Corn], Type[? <: Corn]) ={
  //   Type.of[(A,B)] match{
  //     case '[(Fd[0], Fd[0])] => (Type.of[Fd[0]],Type.of[Fd[0]])
  //     case '[(Bd[0], Bd[0])] => (Type.of[Bd[0]],Type.of[Bd[0]])
  //     case '[(Fd[0] <*> as, Fd[0] <*> bs)] => Type.of
  //   }
  // }

  type removeULsTypeFunc[A <: Corn, B <: Corn] <: MSLens[? <: Corn, ? <: Corn] = (A,B) match{
    case (Fd[0], Fd[0]) => MSLens[A,B]
    case (Bd[0], Bd[0]) => MSLens[A,B]
    case (Fd[n], Fd[m]) => MSLens[A,B]
    case (Bd[n], Bd[m]) => MSLens[A,B]
    case (Fd[0] <*> as, Fd[0] <*> bs) => removeULsTypeFunc[as, bs]
    case (Bd[0] <*> as, Bd[0] <*> bs) => removeULsTypeFunc[as, bs]
    case (Fd[n] <*> as, Fd[m] <*> bs) => removeULsTypeFunc[as, bs] match {
      case MSLens[as2, bs2] => MSLens[Fd[m] <*> as2, Fd[n] <*> bs2]
    }
    case (Bd[n] <*> as, Bd[m] <*> bs) => removeULsTypeFunc[as, bs] match {
      case MSLens[as2, bs2] => MSLens[Bd[m] <*> as2, Bd[n] <*> bs2]
    }
  }

  def removeULsImlp[A <: Corn : Type, B <: Corn : Type](using Quotes)(msl : Expr[MSLens[A,B]]): Expr[removeULsTypeFunc[A,B]] ={
    val out = msl match{
      case '{$f : MSLens[Fd[0], Fd[0]]} => msl
      case '{$f : MSLens[Bd[0], Bd[0]]} => msl
      case '{$f : MSLens[Fd[n], Fd[m]]} => msl
      case '{$f : MSLens[Bd[n], Bd[m]]} => msl
      case '{$f : MSLens[Fd[0] <*> as, Fd[0] <*> bs]} => '{${f}.act(Reals.empty)._2}
      case '{$f : MSLens[Bd[0] <*> as, Bd[0] <*> bs]} => '{${f}.act(Reals.empty)._2}
      case '{$f : MSLens[Fd[n] <*> as, Fd[m] <*> bs]} => {
        val action = '{(x : Reals[n]) => {
          val (output, remain) = ${f}.act(x)
          (output, ${removeULsImlp('remain)})
        }}
        Type.of[removeULsTypeFunc[as, bs]] match {
          case '[MSLens[as2, bs2]] => '{MSLens[Fd[n] <*> as2, Fd[n] <*> bs2](${action}.asInstanceOf[ActionT[Fd[n] <*> as2, Fd[n] <*> bs2]])}
        }
      }
      case '{$f : MSLens[Bd[n] <*> as, Bd[m] <*> bs]} => {
        val action = '{(x : Reals[m]) => {
          val (output, remain) = ${f}.act(x)
          (output, ${removeULsImlp('remain)})
        }}
        Type.of[removeULsTypeFunc[as, bs]] match {
          case '[MSLens[as2, bs2]] => '{MSLens[Bd[n] <*> as2, Bd[n] <*> bs2](${action}.asInstanceOf[ActionT[Bd[n] <*> as2, Bd[n] <*> bs2]])}
        }
      }
    }
    out.asExprOf[removeULsTypeFunc[A,B]]
  }

}