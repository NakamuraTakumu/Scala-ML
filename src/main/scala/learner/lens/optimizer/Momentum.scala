package learner.lens.optimizer

import learner.InitialParaPropagateLens
import learner.utils.*
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}
import learner.utils.given

case class Momentum[N <: Int : toI](lr: Double, gamma: Double) extends OptimizerLens[N, Doubling] {
  override def g(a: Reals[Doubling[N]]): Reals[N] = a.takeRight[N]

  override def p(a: Reals[Doubling[N]], grad: Reals[N]): Reals[Doubling[N]] = {
    //val (s, p) = a.divide[2, N][0]
    val as = a.divide[2, N]
    val s = as(0)
    val p = as(1)
    val sarray = s.array
    val parray = p.array
    val barray = grad.array
    val c = lr
    val g = gamma

    val results = new Array[Double](toI[N])
    val resultp = new Array[Double](toI[N])

    val runner = new com.aparapi.Kernel {
      def run(): Unit = {
        val i = getGlobalId(0)
        results(i) = gamma * sarray(i) - c * barray(i)
        resultp(i) = parray(i) + results(i)
      }
    }
    runner.execute(com.aparapi.Range.create(toI[N]))
    runner.dispose()
    SizedArray[2, Reals[N]](Reals(results *), Reals(resultp *)).flatten
  }

  override def generateInitialState(): Reals[Doubling[N] - N] = Reals.create(_ => 0)

  override def getParam(p: Reals[Doubling[N]]): Reals[N] = p.takeRight[N]

  override def getState(p: Reals[Doubling[N]]): Reals[Doubling[N] - N] = p.take[N].asInstanceOf[Reals[Doubling[N] - N]]
}
