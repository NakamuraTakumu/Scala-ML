package learner.utils
import scala.quoted.*


object MacroUtil{
  def etr(using Quotes)[A <:AnyKind : Type] = {
    import quotes.reflect.*
    TypeRepr.of[A].simplified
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
}
