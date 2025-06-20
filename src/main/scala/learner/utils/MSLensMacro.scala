package learner.utils
import scala.quoted.*
import learner.utils.MSLens.Laminate
import learner.utils.MSLens.Concat
import learner.utils.MSLens.ActionT
import learner.utils.MacroUtil.* 

object MSLensMacro{
  def monProdMSLensImpl[A <: Corn : Type, B <: Corn : Type, C <: Corn : Type, D <: Corn : Type](using Quotes)
    (mor1 : Expr[MSLens[A,B]], mor2 : Expr[MSLens[C,D]]):Expr[MSLens[Concat[A,C], Concat[B,D]]] = {
    mor1 match {
      case '{$f : MSLens[Fd[n] <*> aRemain , Fd[m] <*> bRemain]} => '{
        val action: ActionT[Fd[n] <*> Concat[aRemain, C], Fd[m] <*> Concat[bRemain, D]]= (x:Reals[n]) => {
          val (out, remain) = ${f}.act(x)
          (out, ${monProdMSLensImpl('{remain}, mor2)})
        }
        MSLens[Concat[Fd[n] <*> aRemain, C], Concat[Fd[m] <*> bRemain, D]](action)
      }.asExprOf[MSLens[Concat[A,C], Concat[B,D]]]

      case '{$f : MSLens[Bd[n] <*> aRemain , Bd[m] <*> bRemain]} => '{
        val action: ActionT[Bd[n] <*> Concat[aRemain, C], Bd[m] <*> Concat[bRemain, D]]= (x:Reals[m]) => {
          val (out, remain) = ${f}.act(x)
          (out, ${monProdMSLensImpl('{remain}, mor2)})
        }
        MSLens[Concat[Bd[n] <*> aRemain, C], Concat[Bd[m] <*> bRemain, D]](action)
      }.asExprOf[MSLens[Concat[A,C], Concat[B,D]]]

      case '{$f : MSLens[Fd[n], Fd[m]]} => '{
        val action: ActionT[Fd[n] <*>  C, Fd[m] <*> D]= (x:Reals[n]) => {
          val out = ${f}.act(x)
          (out, ${mor2})
        }
        MSLens[Concat[Fd[n], C], Concat[Fd[m], D]](action)
      }.asExprOf[MSLens[Concat[A,C], Concat[B,D]]]

      case '{$f : MSLens[Bd[n], Bd[m]]} => '{
        val action: ActionT[Bd[n] <*>  C, Bd[m] <*> D]= (x:Reals[m]) => {
          val out = ${f}.act(x)
          (out, ${mor2})
        }
        MSLens[Concat[Bd[n], C], Concat[Bd[m], D]](action)
      }.asExprOf[MSLens[Concat[A,C], Concat[B,D]]]
    }
  }

  def laminateMSLensImpl[A <: Corn : Type, B <: Corn : Type, C <: Corn : Type, D <: Corn : Type](using Quotes)
    (mor1 : Expr[MSLens[A,B]], mor2 : Expr[MSLens[C,D]]):Expr[MSLens[Laminate[A,C], Laminate[B,D]]] = {
    val action12 = '{(${mor1}, ${mor2})}
    action12 match{
      case '{($f : MSLens[Fd[n] <*> aRemain , Fd[m] <*> bRemain], $g : MSLens[Fd[l] <*> cRemain ,Fd[k] <*> dRemain])} => '{
        val action = (x : Reals[n + l]) => {
          val (rn, rl) = x.split[n,l](using ${summonM[toI[n]]}, ${summonM[toI[l]]})
          val (rm, remain1) = ${f}.act(rn)
          val (rk, remain2) = ${g}.act(rl)
          val mslens1 = MSLens[aRemain,bRemain](remain1.act)
          val mslens2 = MSLens[cRemain,dRemain](remain2.act)
          (rm.++(rk)(using ${summonM[toI[k]]}), ${laminateMSLensImpl('{remain1},'{remain2})})
        }
        MSLens[Laminate[Fd[n] <*> aRemain, Fd[l] <*> cRemain], Laminate[Fd[m] <*> bRemain, Fd[k] <*> dRemain]](action)
      }.asExprOf[MSLens[Laminate[A,C], Laminate[B,D]]]

      case '{($f : MSLens[Bd[n] <*> aRemain , Bd[m] <*> bRemain], $g : MSLens[Bd[l] <*> cRemain ,Bd[k] <*> dRemain])} => '{
        val action = (x : Reals[m + k]) => {
          val (rm, rk) = x.split[m,k](using ${summonM[toI[m]]}, ${summonM[toI[k]]})
          val (rn, remain1) = ${f}.act(rm)
          val (rl, remain2) = ${g}.act(rk)
          val mslens1 = MSLens[aRemain,bRemain](remain1.act)
          val mslens2 = MSLens[cRemain,dRemain](remain2.act)
          (rn.++(rl)(using ${summonM[toI[l]]}),${laminateMSLensImpl('{remain1},'{remain2})})
        }
        MSLens[Laminate[Bd[n] <*> aRemain, Bd[l] <*> cRemain], Laminate[Bd[m] <*> bRemain, Bd[k] <*> dRemain]](action)
      }.asExprOf[MSLens[Laminate[A,C], Laminate[B,D]]]

      case '{($f : MSLens[Fd[n], Fd[m]], $g : MSLens[Fd[l], Fd[k]])} => '{
        val action = (x : Reals[n + l]) => {
          val (rn, rl) = x.split[n,l](using ${summonM[toI[n]]}, ${summonM[toI[l]]})
          val rm = ${f}.act(rn)
          val rk = ${g}.act(rl)
          rm.++(rk)(using ${summonM[toI[k]]})
        }
        MSLens[Laminate[Fd[n], Fd[l]], Laminate[Fd[m], Fd[k]]](action)
      }.asExprOf[MSLens[Laminate[A,C], Laminate[B,D]]]

      case '{($f : MSLens[Bd[n], Bd[m]], $g : MSLens[Bd[l], Bd[k]])} => '{
        val action = (x : Reals[m + k]) => {
          val (rm, rk) = x.split[m,k](using ${summonM[toI[m]]}, ${summonM[toI[k]]})
          val rn = ${f}.act(rm)
          val rl = ${g}.act(rk)
          rn.++(rl)(using ${summonM[toI[l]]})
        }
        MSLens[Laminate[Bd[n], Bd[l]], Laminate[Bd[m], Bd[k]]](action)
      }.asExprOf[MSLens[Laminate[A,C], Laminate[B,D]]]
    }
  }

  def compMSLensImpl[A <: Corn : Type, B <: Corn : Type, C <: Corn : Type](using Quotes)
    (mor1 : Expr[MSLens[A,B]], mor2 : Expr[MSLens[B,C]]) : Expr[MSLens[A,C]] ={
    import quotes.reflect.*
    val action12 = '{(${mor1}, ${mor2})}
      action12 match{
        case '{type m <: Int; type bRemain <: Corn; ($f : MSLens[Fd[n] <*> aRemain ,Fd[`m`] <*> `bRemain`], $g : MSLens[Fd[`m`] <*> `bRemain` ,Fd[l] <*> cRemain])} => '{
          val action = (x : Reals[n]) =>{
            val (rm, remain1) = ${f}.act(x)
            val (rl, remain2) = ${g}.act(rm)
            val mslens1 = MSLens[aRemain,bRemain](remain1.act)
            val mslens2 = MSLens[bRemain,cRemain](remain2.act)
            (rl, ${compMSLensImpl[aRemain,bRemain,cRemain]('{mslens1}, '{mslens2})})
          }
          MSLens[Fd[n] <*> aRemain,Fd[l] <*> cRemain](action)
        }.asExprOf[MSLens[A,C]]

        case '{type m <: Int; type bRemain <: Corn; ($f : MSLens[Bd[n] <*> aRemain ,Bd[`m`] <*> `bRemain`], $g : MSLens[Bd[`m`] <*> `bRemain` ,Bd[l] <*> cRemain])} => '{
          val action = (x : Reals[l]) =>{
            val (rl, remain2) = ${g}.act(x)
            val (rm, remain1) = ${f}.act(rl)
            val mslens1 = MSLens[aRemain,bRemain](remain1.act)
            val mslens2 = MSLens[bRemain,cRemain](remain2.act)
            (rm, ${compMSLensImpl('{mslens1}, '{mslens2})})
          }
          MSLens[Bd[n] <*> aRemain,Bd[l] <*> cRemain](action)
        }.asExprOf[MSLens[A,C]]

        case '{type m <: Int; ($f : MSLens[Fd[n],Fd[`m`]], $g : MSLens[Fd[`m`],Fd[l]])} => '{
          val action = (x : Reals[n]) =>{
            val rm = ${f}.act(x)
            val rl = ${g}.act(rm)
            rl
          }
          MSLens[Fd[n],Fd[l]](action)
        }.asExprOf[MSLens[A,C]]

        case '{type m <: Int;($f : MSLens[Bd[n],Bd[`m`]], $g : MSLens[Bd[`m`],Bd[l]])} => '{
          val action = (x : Reals[l]) =>{
            val rl = ${g}.act(x)
            val rm = ${f}.act(rl)
            rm
          }
          MSLens[Bd[n],Bd[l]](action)
        }.asExprOf[MSLens[A,C]]
      }
    }
}
