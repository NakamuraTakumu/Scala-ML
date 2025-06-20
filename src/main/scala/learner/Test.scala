package learner

import learner.utils.*
import java.io.{FileDescriptor, FileOutputStream, OutputStream, PrintStream}
import learner.utils.{given_toI_+, given_toI_*, given_toI_N}
import learner.utils.given
import scala.util.NotGiven
import scala.compiletime.ops.int
import learner.utils.FreeCornering.compFreeCornering
import learner.utils.FreeCornering.MSL2FC
import learner.utils.FreeCornering.eraseUnit

object Test {
  def main(args: Array[String]): Unit = {
    val t = IdFd[3]()
    val u = IdFd[0]()
    val test1 = t <*> u
    val test2 = u <*> t
    val test12 = compFreeCornering(test1,test2)
    val freec = MSL2FC (test12)
    val freec2 = FreeCornering.comp(freec, freec)
    type T2 = eraseUnit[Fd[0] <*> (Bd[4] <*> (Fd[3] <*> Fd[0]))]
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
