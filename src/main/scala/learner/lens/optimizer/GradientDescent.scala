package learner.lens.optimizer

import learner.InitialParaPropagateLens
import learner.utils.*
import learner.utils.{given_toI_*, given_toI_+, given_toI_N, given_toI_--}

case class GradientDescent[N <: Int : toI](lr: Double) extends OptimizerLens[N, Identity] {
  override def g(p: Reals[N]): Reals[N] = p

  override def p(p: Reals[N], grad: Reals[N]): Reals[N] = {
    Matrix.addVec(p, grad, 1, -lr)
  }

  override def generateInitialState(): Reals[Identity[N] - N] = Reals.create(_ => 0)

  override def getParam(p: Reals[Identity[N]]): Reals[N] = p

  override def getState(p: Reals[Identity[N]]): Reals[Identity[N] - N] = Reals.empty.asInstanceOf[Reals[Identity[N] - N]]
}
