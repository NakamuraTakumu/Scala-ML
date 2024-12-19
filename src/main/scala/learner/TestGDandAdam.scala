package learner

import learner.LearnerBuilder.{QuadraticErrorFA, adamFA, gradientDescentFA, momentumFA}
import learner.lens.loss.QuadraticError
import learner.lens.optimizer.{GradientDescent, given_MonoidalF_Doubling, given_MonoidalF_Identity, given_MonoidalF_Quadrupling}
import learner.lens.rd.{RdCopy, RdMultMatrixPar, RdReLU, RdVecAdd}
import learner.utils.*
import learner.utils.=>>>=.given
import learner.utils.=>>=.given
import learner.utils.=>=.given
import learner.utils.=%=.given
import learner.utils.given
import learner.lens.optimizer.given_MonoidalF_Quadrupling
import org.jfree.chart.axis.NumberAxis
import org.jfree.chart.plot.{PlotOrientation, XYPlot}
import org.jfree.chart.renderer.xy.XYLineAndShapeRenderer
import org.jfree.chart.{ChartPanel, JFreeChart}
import org.jfree.data.xy.{XYSeries, XYSeriesCollection}
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}
import org.apache.bcel.generic.BASTORE

import javax.swing.{JFrame, WindowConstants}
import scala.util.Random

object TestGDandAdam extends App {
  test()

  def test(): Unit = {
    //type batch = 30
    type batch = 30
    type width = 30
    val lb = new LearnerBuilder(QuadraticErrorFA, adamFA(lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8)))
    val lb2 = new LearnerBuilder(QuadraticErrorFA, gradientDescentFA(0.01))

    val lo = lb.Learner
    val lo2 = lb2.Learner

    var l = lo.LrnrLayerReLUPar[batch, 1, width] >> lo.LrnrLayerReLUPar[batch, width, width] >> lo.LrnrLayerReLUPar[batch, width, width] >> lo.LrnrLayerNonePar[batch, width, 1]
    var l2 = lo2.LrnrLayerReLUPar[batch, 1, width] >> lo2.LrnrLayerReLUPar[batch, width, width] >> lo2.LrnrLayerReLUPar[batch, width, width] >> lo2.LrnrLayerNonePar[batch, width, 1]
    val rnd = new Random(124235)
    l = l.initialize_param(new Random(19875))
    l2 = l2.initialize_param(new Random(19875))
    val func: Double => Double = (x: Double) => Math.sin(x * Math.PI * 2)
    val training = 1
    val losses = Array.ofDim[Double](training)
    val losses2 = Array.ofDim[Double](training)

    //訓練
    for (i <- 0 until training) {
      val input: Reals[batch * 1] = Reals.create[batch](i => rnd.nextDouble()).conversion
      val answer: Reals[batch * 1] = Reals.create[batch](i => func(input(i))).conversion
      l.testAutomaticDiff(0.001, input, answer)
      val result1 = l.training(input, answer, i)
      val result2 = l2.training(input, answer, i)
      l = result1._1
      l2 = result2._1
      losses(i) = result1._2
      losses2(i) = result2._2
    }
    Plot.plotSingleValuePrediction(func, x => l.predict(Reals.createSeq[batch](i => if (i == 0) x else 0).conversion)(0))
    Plot.plotSingleValuePrediction(func, x => l2.predict(Reals.createSeq[batch](i => if (i == 0) x else 0).conversion)(0))
    Plot.plotlosses(SizedArray[2, (String, Reals[training.type])](("adam", Reals(losses *)), ("gd", Reals(losses2 *))))
    //makeGraph(func, x => l.predict(Reals(x))(0))
  }
}


