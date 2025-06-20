package learner.utils
import learner.utils.*
import learner.utils.MSLens.*

trait ParaMSLens[Pi <: Int, Po<: Int, A <: Corn, B <: Corn]{
  def act: ActionT[Fd[Pi] <*> Concat[A, Fd[0]], Fd[0] <*> Concat[B, Fd[Po]]]
}

// object MSLens{
//   def apply[A <:Corn, B<: Corn](action : ActionT[A, B])= new MSLens[A,B]{override def act = action}

//   transparent inline def compMSLens[A <: Corn, B <: Corn, C <: Corn](mor1 : MSLens[A,B], mor2 : MSLens[B,C]):MSLens[A,C] = ${MSLensMacro.compMSLensImpl[A,B,C]('mor1, 'mor2)}
//   transparent inline def laminateMSLens[A <: Corn, B <: Corn, C <: Corn,D <: Corn](mor1 : MSLens[A,B], mor2 : MSLens[C,D]):MSLens[Laminate[A,C], Laminate[B,D]] = ${MSLensMacro.laminateMSLensImpl[A,B,C,D]('mor1, 'mor2)}
//   transparent inline def monProdMSLens[A <: Corn, B <: Corn, C <: Corn,D <: Corn](mor1 : MSLens[A,B], mor2 : MSLens[C,D]):MSLens[Concat[A,C], Concat[B,D]] = ${MSLensMacro.monProdMSLensImpl[A,B,C,D]('mor1, 'mor2)}
// }