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
  //test()
  def test(): Unit = {
    type batch = 20
    type width = 10
    val lb = new LearnerBuilder(QuadraticErrorFA, adamFA(lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8)))
    val lo = lb.Learner
    var l = lo.LrnrLayerReLUPar[batch, 1, width] >> lo.LrnrLayerReLUPar[batch, width, width] >> lo.LrnrLayerReLUPar[batch, width, width] >> lo.LrnrLayerNonePar[batch, width, 1]
    val rnd = new Random(12423)
    l = l.initialize_param(new Random(1975))
    val func: Double => Double = (x: Double) => Math.sin(x * Math.PI * 2)
    val training = 1000

    for (i <- 0 until training) {
      val input = Reals.create[batch](i => rnd.nextDouble())
      val answer = Reals.create[batch](i => func(input(i)))
      val result = l.training(input, answer, i)
      l = result._1
    }
    Plot.plotSingleValuePrediction(func, x => l.predict(Reals.createSeq[batch](i => if (i == 0) x else 0))(0))
  }
}