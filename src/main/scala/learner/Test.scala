package learner

import learner.utils.{+, Reals, toI}
import java.io.{FileDescriptor, FileOutputStream, OutputStream, PrintStream}
import learner.utils.{given_toI_+, given_toI_*, given_toI_N}
import learner.utils.=>>>=.given
import learner.utils.=>>=.given
import learner.utils.=>=.given
import learner.utils.=%=.given

object Test {
  def main(args: Array[String]): Unit = {

  }

  def test[N <: Int : toI](): Reals[N] = {
    Reals.create[N + 0](_ => 0).conversion
  }
}
