package learner.utils

import scala.compiletime.constValue
import scala.compiletime.ops.int.S

type Reals[N <: Int] = SizedArray[N, Double]

object Reals {
  def apply[N <: Int : toI](params: Double*): Reals[N] = {
    //if (params.exists(p => p.isNaN)) throw new Exception("nan")
    SizedArray[N, Double](params *)
  }

  extension [N <: Int : toI](reals: Reals[N])
    def show: String = {
      var str = ""
      reals.array.foreach(x => {
        str = str + ", " + String.format("%+5.3e", x)
      })
      str
    }

  def create[N <: Int : toI](f: Idx[N] => Double): Reals[N] = SizedArray.create(f)

  def createSeq[N <: Int : toI](f: Idx[N] => Double): Reals[N] = SizedArray.createSeq(f)

  def prodWith[N <: Int : toI, M <: Int : toI, X <: Int : toI, Y <: Int : toI](f: Reals[N] => Reals[M], g: Reals[X] => Reals[Y]): Reals[N + X] => Reals[M + Y] = SizedArray.prodWith(f, g)

  def empty: Reals[0] = SizedArray.empty
}
