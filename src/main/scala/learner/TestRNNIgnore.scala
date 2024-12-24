package learner

import com.aparapi.internal.kernel.KernelManager
import learner.LearnerBuilder.{IdentityOptimFA, QuadraticErrorFA, adamFA, gradientDescentFA, identityOptimFA}
import learner.lens.optimizer.{GradientDescent, Quadrupling, given_MonoidalF_Identity, given_MonoidalF_Quadrupling}
import learner.lens.rd.RdCopy
import learner.lens.{LensTranspose, LensUnzip, LensZip}
import learner.utils.=%=.given
import learner.utils.=>=.given
import learner.utils.=>>=.given
import learner.utils.=>>>=.given
import learner.utils.{*, given}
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

object TestRNNIgnore extends App {
  RNNtest()

  def RNNtest() = {
    type N = 1
    type M = 1
    type R = 50 //regression size
    type L = 25 //length of rnn
    type B = 64 //batch size
    val builder: LearnerBuilder[Quadrupling] = new LearnerBuilder(QuadraticErrorFA, adamFA(lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8)))
    val lb = builder.Learner

    def constructLearner[N <: Int : toI, M <: Int : toI, R <: Int : toI, L <: Int : toI, B <: Int : toI](): (builder.Learner[?, L * (B * N), B * M]) = {
      val layer1: builder.Learner[?, (B * R) + (B * N), (B * M) + (B * R)] =
        (lb(LensZip[B, R, N]()) >> lb.LrnrLayerTanhPar[B, R + N, M + R] >> lb(LensUnzip[B, M, R]()))
      type P = layer1.paramT

      given toI[P] with {
        override def v: Int = layer1.arch.paramLength
      }
      //rnnの回帰部分
      val layer1_seq: builder.Learner[?, L * (B * N), L * (B * M)] = lb.RNN[B * N, B * M, L, B * R, P](layer1)
      //最後の系列以外の出力を削除
      val layer2: builder.Learner[0, L * (B * M), B * M] = lb.LrnrDiscard[(L - 1) * B * M].prodWith(lb.LrnrId[B * M]).asInstanceOf
      layer1_seq >> layer2
    }

    var rnn = constructLearner[N, M, R, L, B]()
    val random = new Random(4729469)
    rnn = rnn.initialize_param(random)
    //rnn = rnn.readParams("/params/latest.params")
    //rnn.writeParams
    val training = 1000
    val input_func: Double => Double = (x: Double) => Math.sin(x * Math.PI * 2d)
    val step_rnn = 1d / 100d
    Range(0, training).foreach(i => {
//      val input: Reals[L * (B * N)] = starts.flatMap(start => Reals.createSeq[L](j => input_func(start + j * step_rnn))).transpose[B, L]
//      val answer: SizedArray[B, Double] = starts.map(start => input_func(start + toI[L] * step_rnn))
      //rnn.testAutomaticDiff(0.0001, input,answer)

      val withoutOptim = new LearnerBuilder(QuadraticErrorFA, identityOptimFA)
      val lb_o = withoutOptim.Learner

      var regression : Reals[B*R] = Reals.create(_=>0)

      type P1 = 0 + (M + ((R + N) * M)) + 0
      type P2 = 0 + (R + ((R + N) * R)) + 0
      val nn_1: withoutOptim.Learner[P1, (B * R) + (B * N), B * M] = lb_o(LensZip[B, R, N]()) >> lb_o.LrnrLayerTanhPar[B, R + N, M]
      val nn_2: withoutOptim.Learner[P2, (B * R) + (B * N), B * R] = lb_o(LensZip[B, R, N]()) >> lb_o.LrnrLayerTanhPar[B, R + N, R]
      val starts = Reals.create[B](_ => random.nextDouble())
      Range(0,toI[L]).foreach(j => {
        val input_l : Reals[B * N] = Reals.create[B](b => starts(b) + j * step_rnn).asInstanceOf
        val answer_l: Reals[B * M] = Reals.create[B](b => starts(b) + (j + 1) * step_rnn).asInstanceOf
        val b = nn_1.learning_algo.g(nn_1.params, regression ++ input_l)
        val r = nn_2.learning_algo.g(nn_2.params, regression ++ input_l)

        val (p1, back1) = nn_1.learning_algo.p(nn_1.params, regression ++ input_l, answer_l)
        val (p2, back2) = nn_2.learning_algo.p(nn_2.params, regression ++ input_l, r)
      })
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

    var rnn_single: builder.Learner[?, L * (1 * N), 1 * M] = constructLearner[N, M, R, L, 1]()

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



