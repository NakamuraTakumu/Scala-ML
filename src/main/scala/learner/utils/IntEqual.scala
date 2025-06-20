package learner.utils

import learner.lens.{Lens, ParaLens}
import =%=.singleton
import scala.annotation.targetName
import scala.quoted.*
import scala.collection.immutable.Map.Map2
import scala.compiletime.ops.int.S
import scala.reflect.ClassTag
import scala.util.NotGiven
import scala.compiletime.ops.int

trait =%=[A <: Int, B <: Int] {
}

transparent inline given typesEqual[A<: Int, B<:Int]: (A =%= B)  =
  ${IntEqualMacro.typesEqualImpl[A,B]}

object =%={
  def singleton[A<:Int, B<:Int] = new =%=[A,B]{}
}

