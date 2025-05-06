package learner

import learner.utils.*
import java.io.{FileDescriptor, FileOutputStream, OutputStream, PrintStream}
import learner.utils.{given_toI_+, given_toI_*, given_toI_N}
import learner.utils.given
import scala.util.NotGiven
import scala.compiletime.ops.int

object Test {
  def main(args: Array[String]): Unit = {

  }

  def test[N <: Int : toI](): Reals[N] = {
    Reals.create[N + 0](_ => 0).conversion
  }

  def test2[A<:Int, B<:Int, C<:Int]() ={
    summon[A + 0 =%= A]
    summon[0 + A =%= A]
    summon[(A + B) + C =%= A + (B + C)]
    summon[NotGiven[A + B =%= B + A]]

    summon[A * 1 =%= A]
    summon[1 * A =%= A]
    summon[A * 0 =%= 0]
    summon[0 * A =%= 0]
    summon[(A * B) * C =%= A * (B * C)]
    summon[NotGiven[A * B =%= B * A]]

    summon[(A + B) * C =%= (A * C) + (B * C)]
    summon[NotGiven[C * (A + B) =%= (C * A) + (C * B)]]

    summon[(A + 1) * B =%= (A * B) + (1 * B)]
  }
}
