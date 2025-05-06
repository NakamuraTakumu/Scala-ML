package learner.lens.optimizer

import learner.lens.optimizer.{MonoidalF, OptimizerLens}
import learner.utils.gpu.KernelAdam
import learner.utils.{ForallInt, given_toI_*, given_toI_+, given_toI_--, given_toI_N, *}
import org.slf4j.Logger
import learner.utils.Reals.show
import learner.utils.{* , given}

case class Adam[N <: Int : toI](lr: Double, beta1: Double, beta2: Double, delta: Double) extends OptimizerLens[N, Quadrupling] {
  override def getParam(p: Reals[Quadrupling[N]]): Reals[N] = {
    //    println("-------------")
    //    println(toI[N])
    //    println(toI[Quadrupling[N]])
    //    println(p.length)
    //    println("-------------")

    p.takeRight[N]
  }

  override def getState(p: Reals[Quadrupling[N]]): Reals[Quadrupling[N] - N] = p.take[Quadrupling[N] - N]

  override def generateInitialState(): Reals[Quadrupling[N] - N] = Reals.create(_ => 0)

  override def g(a: Reals[Quadrupling[N]]): Reals[N] = getParam(a)

  override def p(a: Reals[Quadrupling[N]], grad: Reals[N]): Reals[Quadrupling[N]] = {
    val params = a.divide[4, N]
    val t = params(0)
    val m = params(1)
    val v = params(2)
    val p = params(3)

    val kernel = KernelAdam(toI[N])
    kernel.tarray = t.array
    kernel.marray = m.array
    kernel.varray = v.array
    kernel.parray = p.array
    kernel.gradarray = grad.array

    kernel.resultt = new Array[Double](toI[N])
    kernel.resultm = new Array[Double](toI[N])
    kernel.resultv = new Array[Double](toI[N])
    kernel.resultp = new Array[Double](toI[N])
    kernel.hyperparam = Array(lr, beta1, beta2, delta)

    kernel.put(kernel.tarray).put(kernel.marray).put(kernel.varray).put(kernel.parray).put(kernel.gradarray)
      .put(kernel.resultt).put(kernel.resultm).put(kernel.resultv).put(kernel.resultp).put(kernel.hyperparam)
    kernel.execute(com.aparapi.Range.create(toI[N]))
    kernel.get(kernel.resultt).get(kernel.resultm).get(kernel.resultv).get(kernel.resultp)


    SizedArray[4, Reals[N]](Reals(kernel.resultt.clone() *), Reals(kernel.resultm.clone() *), Reals(kernel.resultv.clone() *), Reals(kernel.resultp.clone() *)).flatten
  }

  override def showDebug(logger: Logger, ps: Reals[Quadrupling[N]]): Unit = {
    val params = ps.divide[4, N]
    val t = params(0)
    val m = params(1)
    val v = params(2)
    val p = params(3)
    logger.info("Statem:" + m.show)
    logger.info("Statev:" + v.show)
  }
}