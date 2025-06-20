package learner.utils
import scala.quoted.*
import learner.utils.*
import scala.collection.IndexedSeqView.Id
import learner.utils.MSLens.Concat
import learner.utils.MSLens.ActionT

object FreeCorneringMacro{
  type I = Fd[0] | Bd[0]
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
        // val t = Type.of[action.type]
        // t match {
        //   case '[Reals[`n`] => (Reals[`l`], MSLens[as2, cs2])] => '{MSLens[Fd[n] <*> as2, Fd[l] <*> cs2](${action.asExprOf[Reals[n] => (Reals[l], MSLens[as2, cs2])]})}.asExprOf[MSLens[a <*> ?, c <*> ?]]
        // }
        val tpe = compFreeCorneringTypeFunc[Fd[n] <*> as, Fd[`m`] <*> bs1,Fd[`m`] <*> bs2, Fd[l] <*> cs]
        tpe match{
          case '[MSLens[tpea,tpeb]] => '{MSLens[tpea, tpeb](${action}.asInstanceOf[ActionT[tpea, tpeb]])}
        }
        
        // action match{
        //   case '{ $ac : (Reals[`n`] => (Reals[`l`], MSLens[as2, cs2]))} => '{
        //     MSLens[Fd[n] <*> as2, Fd[l] <*> cs2](${ac})
        //   }
        //   case '{$ac : a} => throw new Exception(s"${TypeRepr.of[a].show} : ${TypeRepr.of[n].show} : ${TypeRepr.of[l].show}") 
        // }
      }

      case '{type m<:Int;($f : MSLens[Bd[n] <*> as, Bd[`m`] <*> bs1], $g : MSLens[Bd[`m`] <*> bs2, Bd[l] <*> cs])} => {
        val action = '{(x : Reals[l]) =>{
          val (rm, remain2) = ${g}.act(x)
          val (rn, remain1) = ${f}.act(rm)
          (rn, FreeCornering.compFreeCornering(remain1,remain2))
        }}
        // action match{
        //   case '{ $ac : (Reals[`l`] => (Reals[`n`], MSLens[as2, cs2]))} => '{
        //     MSLens[Bd[n] <*> as2, Bd[l] <*> cs2](${ac})
        //   }
        // }
        val tpe = compFreeCorneringTypeFunc[Fd[n] <*> as, Fd[`m`] <*> bs1,Fd[`m`] <*> bs2, Fd[l] <*> cs]
        tpe match{
          case '[MSLens[tpea,tpeb]] => '{MSLens[tpea, tpeb](${action}.asInstanceOf[ActionT[tpea, tpeb]])}
        }
        // val t = Type.of[action.type]
        // t match {
        //   case '[Reals[`l`] => (Reals[`n`], MSLens[as2, cs2])] => '{MSLens[Bd[n] <*> as2, Bd[l] <*> cs2](${action.asExprOf[Reals[l] => (Reals[n], MSLens[as2, cs2])]})}.asExprOf[MSLens[a <*> ?, c <*> ?]]
        // }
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
    //0.asInstanceOf
  }

  // def insertFd(using Quotes)[n <:Int : Type, m <: Int: Type, remainA2<: Corn: Type, remainA<:Corn: Type, remainB<:Corn: Type](f : Expr[MSLens[Fd[n] <*> remainA, Fd[m] <*> remainB]])={

  // }

  // def skipInsertFd(using Quotes)[n <:Int : Type, m <: Int: Type, remainA2<: Corn: Type, remainA<:Corn: Type, remainB<:Corn: Type](f : Expr[MSLens[Fd[n] <*> remainA, Fd[m] <*> remainB]]): Expr[MSLens[Fd[n] <*> remainA2, ? <: Fd[m] <*> ? <: Corn]]={
  //   val action = '{(x : Reals[n]) =>{
  //     val (out, remain) = ${f}.act(x)
  //     (out, FreeCornering.insertUnitLines[remainA,remainB,remainA2](remain))
  //   }}
  //   action match{
  //     case '{${ac} : (Reals[`n`] => (Reals[`m`], MSLens[`remainA2`, remainB2]))} =>{
  //       '{MSLens[Fd[n] <*> remainA2, Fd[m] <*> remainB2](${ac})}
  //     }
  //   }
  // }

  // def skipInsertBd(using Quotes)[n <:Int : Type, m <: Int: Type, remainA2<: Corn: Type, remainA<:Corn: Type, remainB<:Corn: Type](f : Expr[MSLens[Bd[n] <*> remainA, Bd[m] <*> remainB]]): Expr[MSLens[Bd[n] <*> remainA2, ? <: Bd[m] <*> ? <: Corn]]={
  //   val action = '{(x : Reals[m]) =>{
  //     val (out, remain) = ${f}.act(x)
  //     (out, FreeCornering.insertUnitLines[remainA,remainB,remainA2](remain))
  //   }}
  //   action match{
  //     case '{${ac} : (Reals[`m`] => (Reals[`n`], MSLens[`remainA2`, remainB2]))} =>{
  //       '{MSLens[Bd[n] <*> remainA2, Bd[m] <*> remainB2](${ac})}
  //     }
  //   }
  // }

  // def insertUnitLinesImpl[A <: Corn : Type, B <: Corn : Type, A2 <: Corn : Type](using Quotes)(msl : Expr[MSLens[A,B]]) : Expr[MSLens[A2, ? <: Corn]] ={

  //   (Type.of[A2]) match{
  //     case '[Fd[0] <*> remainA2] => msl match{ case '{$f : MSLens[Fd[0] <*> remainA, Fd[m] <*> remainB]}
  //       => skipInsertFd[0,m,remainA2,remainA,remainB](f)
  //     }
  //     case '[Bd[0] <*> remainA2] => msl match{ case '{$f : MSLens[Bd[0] <*> remainA, Bd[m] <*> remainB]}
  //       => skipInsertBd[0,m,remainA2,remainA,remainB](f)
  //     }
  //     case '[Fd[n] <*> remainA2] => msl match{ case '{$f : MSLens[Bd[`n`] <*> remainA, Bd[m] <*> remainB]}
  //       => skipInsertBd[n,m,remainA2,remainA,remainB](f)
  //     }
  //     case '[Bd[n] <*> remainA2] => msl match{ case '{$f : MSLens[Bd[`n`] <*> remainA, Bd[m] <*> remainB]}
  //       => skipInsertBd[n,m,remainA2,remainA,remainB](f)
  //     }
  //     case '[Fd[0] <*> remainA2] => msl match{ case '{$f : MSLens[Fd[n] <*> remainA, Fd[m] <*> remainB]}
  //       => //skipInsertFd[0,m,remainA2,remainA,remainB](f)
  //     }

  //   }
  //   0.asInstanceOf
  // }

  // def typesEqualImpl[A <: Corn : Type, B <: Corn : Type](using Quotes) : Expr[FreeCornEqual[A,B]] ={
  //   import quotes.reflect.*
  //   val tpeA = reduceTypeImpl[A]
  //   val tpeB = reduceTypeImpl[B]
  //   (tpeA, tpeB) match{
  //     case ('[a], '[b]) => {
  //       if(TypeRepr.of[a] =:= TypeRepr.of[b]){
  //         '{FreeCornEqual.instance[A,B]}
  //       }else{
  //         report.errorAndAbort(s"not equal ${TypeRepr.of[A].show} and ${TypeRepr.of[B].show} which are reduced to ${TypeRepr.of[a].show} and ${TypeRepr.of[b].show}")
  //       }
  //     }
  //     case (_, _) => report.errorAndAbort("error")
  //   }
  // }
    
  // def reduceTypeImpl[A <: Corn : Type](using Quotes) : Type[? <: Corn]={
  //   import quotes.reflect.*
  //   val tpe = Type.of[A]
  //   tpe match{
  //     case '[Fd[0] <*> remain] => reduceTypeImpl[remain]
  //     case '[Bd[0] <*> remain] => reduceTypeImpl[remain]
  //     // case '[Fd[n] <*> (Fd[m] <*> remain)] => IntEqualMacro.typeReduce(TypeRepr.of[n+m]).asType match{
  //     //   case '[type nm <: Int; nm] => reduceTypeImpl[Fd[nm] <*> remain]
  //     // }
  //     // case '[Bd[n] <*> (Bd[m] <*> remain)] => IntEqualMacro.typeReduce(TypeRepr.of[n+m]).asType match{
  //     //   case '[type nm <: Int; nm] => reduceTypeImpl[Bd[nm] <*> remain]
  //     // }
  //     case '[Fd[n] <*> (Bd[m] <*> remain)] => reduceTypeImpl[Bd[m] <*> remain] match{
  //       case '[type bdmremain <: Corn; bdmremain] => Type.of[Fd[n] <*> bdmremain]
  //     }
  //     case '[Bd[n] <*> (Fd[m] <*> remain)] => reduceTypeImpl[Fd[m] <*> remain] match{
  //       case '[type fdmremain <: Corn; fdmremain] => Type.of[Bd[n] <*> (fdmremain)]
  //     }

  //     case '[Fd[n] <*> Bd[m]] => tpe
  //     case '[Bd[n] <*> Fd[m]] => tpe
  //     case '[Fd[0]] => tpe
  //     case '[Bd[0]] => Type.of[Fd[0]]
  //     case '[Fd[n]] => tpe
  //     case '[Bd[n]] => tpe
  //     case _ => tpe 
  //   }
  // }
}