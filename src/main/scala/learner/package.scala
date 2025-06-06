
import learner.utils.SizedArray
import learner.utils.toI
import learner.utils.Idx
import scala.reflect.ClassTag
package object learner {
  // given forget[N <:Int : toI, T : ClassTag] : Conversion[SizedArray[N, T], Array[T]] with {
  //   override def apply(x: SizedArray[N, T]): Array[T] = x.array
  // }

  given toInt[N <: Int : toI]: Conversion[Idx[N], Int] with{
    override def apply(x: Idx[N]): Int = x.int
  }
}
