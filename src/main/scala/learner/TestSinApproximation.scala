package learner

import learner.LearnerBuilder.{QuadraticErrorFA, adamFA, gradientDescentFA, momentumFA}
import learner.lens.loss.QuadraticError
import learner.lens.optimizer.{GradientDescent, given_MonoidalF_Doubling, given_MonoidalF_Identity}
import learner.lens.optimizer.given_MonoidalF_Quadrupling
import learner.lens.rd.{RdCopy, RdMultMatrixPar, RdReLU, RdVecAdd}
import learner.utils.*
import learner.utils.given
import org.jfree.chart.axis.NumberAxis
import org.jfree.chart.plot.{PlotOrientation, XYPlot}
import org.jfree.chart.renderer.xy.XYLineAndShapeRenderer
import org.jfree.chart.{ChartPanel, JFreeChart}
import org.jfree.data.xy.{XYSeries, XYSeriesCollection}
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}
import =>>>=.given
import =>>=.given
import =>=.given
import =%=.given
import learner.utils.toI.indT

import java.io.{FileOutputStream, PrintStream}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import javax.swing.{JFrame, WindowConstants}
import scala.util.Random

object TestSinApproximation extends App {
  test()
  def test(): Unit = {
    type batch = 64
    type width = 50
    type N = 1
    type M = 1
    val lb = new LearnerBuilder(QuadraticErrorFA, adamFA(lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8)))
    val lo = lb.Learner
    var l = lo.LrnrLayerReLUPar2[batch, N, width] >> lo.LrnrLayerReLUPar2[batch, width, width] >> lo.LrnrLayerReLUPar2[batch, width, width] >> lo.LrnrLayerNonePar2[batch, width, M]

    val rnd = new Random(148654)
    l = l.initialize_param(rnd)
    val func: Double => Double = (x: Double) => Math.sin(x * Math.PI * 2)
    val training = 500

    for (i <- 0 until training) {
      val input = Reals.create[batch * N](i => rnd.nextDouble())
      val answer = Reals.create[batch * M](i => func(input(i)))
      val result = l.training(input, answer, i)
      l = result._1
//      l.predict(input)
//      println("-----------------------------")
//      l2.predict(input)
//
//      l.testAutomaticDiff(0.0001, input, answer)
//      l2.testAutomaticDiff(0.0001, input, answer)
    }
    Plot.plotSingleValuePrediction(func, x => l.predict(Reals.createSeq[batch](i => if (i == 0) x else 0))(0))
  }
}