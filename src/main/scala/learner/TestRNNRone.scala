package learner

import com.aparapi.internal.kernel.KernelManager
import learner.LearnerBuilder.{QuadraticErrorFA, adamFA, gradientDescentFA}
import learner.lens.optimizer.{GradientDescent, Quadrupling, given_MonoidalF_Identity, given_MonoidalF_Quadrupling}
import learner.lens.rd.RdCopy
import learner.lens.{LensTranspose, LensUnzip, LensZip}
import learner.utils.=%=.given
import learner.utils.=>=.given
import learner.utils.=>>=.given
import learner.utils.=>>>=.given
import learner.utils.given
import learner.utils.*
import org.jfree.chart.axis.NumberAxis
import org.jfree.chart.plot.{PlotOrientation, XYPlot}
import org.jfree.chart.renderer.xy.XYLineAndShapeRenderer
import org.jfree.chart.{ChartPanel, JFreeChart}
import org.jfree.data.xy.{XYSeries, XYSeriesCollection}

import java.io.{FileInputStream, FileOutputStream, PrintStream}
import java.nio.file.Path
import java.nio.{ByteBuffer, DoubleBuffer}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import java.util.Date
import javax.swing.{JFrame, WindowConstants}
import scala.util.Random

object TestRNNRone extends App {
  RNNtest()

  def RNNtest() = {
    type N = 1
    type M = 1
    type R = 1 //regression size
    type Mid = 50
    type L = 25 //length of rnn
    type B = 64 //batch size
    val builder: LearnerBuilder[Quadrupling] = new LearnerBuilder(QuadraticErrorFA, adamFA(lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8)))
    val lb = builder.Learner

    def constructLearner[L <: Int : toI, B <: Int : toI, Mid <: Int : toI](): (builder.Learner[?, L * (B * 1), B * 1]) = {
      val t: builder.Learner[0, B * 1, (B * 1) + (B * 1)] = lb(RdCopy[B * 1, 2]).asInstanceOf
      val layer1: builder.Learner[?, (B * 1) + (B * 1), (B * 1) + (B * 1)] =
        (lb(LensZip[B, 1, 1]()) >> lb.LrnrLayerTanhPar[B, 1 + 1, Mid] >> lb.LrnrLayerTanhPar[B, Mid, 1] >> t)
      type P = layer1.paramT

      given toI[P] with {
        override def v: Int = layer1.arch.paramLength
      }
      //rnnの回帰部分
      val layer1_seq: builder.Learner[?, L * (B * 1), L * (B * 1)] = lb.RNN[B * 1, B * 1, L, B * 1, P](layer1)
      //最後の系列以外の出力を削除
      val layer2: builder.Learner[0, L * (B * 1), B * 1] = lb.LrnrDiscard[(L - 1) * B * 1].prodWith(lb.LrnrId[B * 1]).asInstanceOf
      layer1_seq >> layer2
    }

    var rnn = constructLearner[L, B, Mid]()
    val random = new Random(4729469)
    rnn = rnn.initialize_param(random)
    //rnn = rnn.readParams("/params/latest.params")
    //rnn.writeParams
    val training = 100
    val input_func: Double => Double = (x: Double) => Math.sin(x * Math.PI * 2d)
    val step_rnn = 1d / 100d
    Range(0, training).foreach(i => {
      val starts = Reals.createSeq[B](j => random.nextDouble())
      val input: Reals[L * (B * N)] = starts.flatMap(start => Reals.createSeq[L](j => input_func(start + j * step_rnn))).transpose[B, L]
      val answer = starts.map(start => input_func(start + toI[L] * step_rnn))
      //rnn.testAutomaticDiff(0.0001, input,answer)
      val result = rnn.training(input, answer, i)
      rnn = result._1
    })

    val frame = new JFrame()
    frame.setDefaultCloseOperation(WindowConstants.EXIT_ON_CLOSE)
    frame.setBounds(10, 10, 500, 500)
    frame.setTitle("グラフサンプル")

    val start = 0
    val end = 2
    val samples = 1000

    val series_ans = new XYSeries("ans")
    val series_pred = new XYSeries("pred")

    var rnn_single: builder.Learner[?, L * (1 * N), 1 * M] = constructLearner[L, 1, Mid]()

    rnn_single = rnn_single.setParam(rnn.params.asInstanceOf)
    var input_plot = Reals.createSeq[L](j => {
      input_func(0 + step_rnn * j)
    })

    println(input_plot)

    for (i <- 0 until samples) {
      val x = step_rnn * i
      val output: Reals[1] = rnn_single.predict(input_plot).conversion
      println(output(0))
      series_ans.add(x, input_func(x))
      series_pred.add(x + toI[L] * step_rnn, output(0))
      input_plot = (input_plot.takeRight[L - 1] ++ output).asInstanceOf
    }

    val series = new XYSeriesCollection();
    series.addSeries(series_ans)
    series.addSeries(series_pred)

    val xAxis = new NumberAxis("X")
    xAxis.setAutoRangeIncludesZero(false)
    val yAxis = new NumberAxis("Y")
    val plot = new XYPlot()
    plot.setDomainAxis(xAxis)
    plot.setRangeAxis(yAxis)
    plot.setOrientation(PlotOrientation.VERTICAL)
    plot.setDataset(0, series)
    plot.setRenderer(0, new XYLineAndShapeRenderer(true, false))
    val c = new JFreeChart("nn test", JFreeChart.DEFAULT_TITLE_FONT, plot, true);
    frame.getContentPane.add(new ChartPanel(c))
    frame.setVisible(true)
  }
}



