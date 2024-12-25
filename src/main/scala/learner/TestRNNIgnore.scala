package learner

import com.aparapi.internal.kernel.KernelManager
import learner.LearnerBuilder.{QuadraticErrorFA, adamFA, gradientDescentFA, identityOptimFA}
import learner.lens.loss.QuadraticError
import learner.lens.optimizer.{Adam, GradientDescent, Quadrupling, given_MonoidalF_Identity, given_MonoidalF_Quadrupling}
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
    type R = 5//50 //regression size
    type L = 5//25 //length of rnn
    type B = 10//64 //batch size
    val builder: LearnerBuilder[Quadrupling] = new LearnerBuilder(QuadraticErrorFA, adamFA(lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8)))
    val lb = builder.Learner

    def constructLearner[N <: Int : toI, M <: Int : toI, R <: Int : toI, L <: Int : toI, B <: Int : toI](): (builder.Learner[?, L * (B * N), B * M]) = {
      val layer1: builder.Learner[?, (B * R) + (B * N), (B * M) + (B * R)] =
        (lb(LensZip[B, R, N]()) >> lb.LrnrLayerTanhPar[B, R + N, M + R] >> lb(LensUnzip[B, M, R]()))
//      val layer12: builder.Learner[0 + (0 + (M + R + (R + N * (M + R))) + 0), B * R + (B * N), B * M + (B * R)] =
//          (lb(LensZip[B, R, N]()) >> lb.LrnrLayerTanhPar[B, R + N, M + R] >> lb(LensUnzip[B, M, R]()))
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

    val withoutOptim = new LearnerBuilder(QuadraticErrorFA, identityOptimFA)
    val lb_o = withoutOptim.Learner

    type IgnrT = (B * R) + (B * N)
    type P1 = 0 + (M + ((R + N) * M)) + 0
    type P2 = 0 + (R + ((R + N) * R)) + 0
    type Out1 = B * M
    type Out2 = B * R
    val nn_1: withoutOptim.Learner[P1, IgnrT, Out1] = lb_o(LensZip[B, R, N]()) >> lb_o.LrnrLayerTanhPar[B, R + N, M]
    val nn_2: withoutOptim.Learner[P2, IgnrT, Out2] = lb_o(LensZip[B, R, N]()) >> lb_o.LrnrLayerTanhPar[B, R + N, R]
//    val nn_1: builder.Learner[P1, IgnrT, Out1] = lb(LensZip[B, R, N]()) >> lb.LrnrLayerTanhPar[B, R + N, M]
//    val nn_2: builder.Learner[P2, IgnrT, Out2] = lb(LensZip[B, R, N]()) >> lb.LrnrLayerTanhPar[B, R + N, R]
    //learnerのrunnerだが、パラメータ関連の操作は行わない
    val runner1: Reals[P1 + IgnrT] => (Reals[Out1], Reals[Out1] => Reals[P1 + IgnrT]) = nn_1.learning_algo.runner
    val runner2: Reals[P2 + IgnrT] => (Reals[Out2], Reals[Out2] => Reals[P2 + IgnrT]) = nn_2.learning_algo.runner
    val igrn: Reals[P1 + IgnrT] => (Reals[P1 + IgnrT], Reals[P1 + IgnrT] => (Reals[P1 + IgnrT], Reals[P2] => (Reals[P2 + IgnrT], Reals[P2 + IgnrT] => Reals[P2]))) = Ignoring[IgnrT, P1, P2]().runner

    val runner: Reals[P1 + IgnrT] => (Reals[Out1], Reals[Out1] => (Reals[P1 + IgnrT], Reals[P2] => (Reals[Out2], Reals[Out2] => Reals[P2]))) = parainput => {
      val (predict1, remain) = runner1(parainput)
      (predict1, answer => {
        val modifiedParam1Input = remain(answer)
        (modifiedParam1Input, param2 => {
          val (modifiedParam1, modifiedInput) = modifiedParam1Input.split[P1, IgnrT]
          val (predict2, remain2) = runner2(param2 ++ modifiedInput)
          (predict2, answer2 => {
            val (modifiedParam2, modifiedInput2) = remain2(answer2).split[P2, IgnrT]
            modifiedParam2
          })
        })
      })
    }
    val forgetDependency: (Reals[P1], Reals[P2], Reals[B * N], Reals[B * M]) => Reals[B * R] => (Reals[Out2], Reals[B * R] => (Reals[B * R], Reals[P1], Reals[P2], Double)) = (param1 : Reals[P1], param2 : Reals[P2], input : Reals[B*N], answer1 : Reals[B*M]) =>{
      val forgottenRunner = (rec : Reals[B*R]) => {
        val (t1, t2) = runner(param1 ++ rec ++ input)
        val loss = QuadraticError[Out1]().loss(t1, answer1)
        val (modifiedParam1Input, remain1) = t2(answer1)
        val (modifiedParam1, modifiedRecInput1) = modifiedParam1Input.split[P1, IgnrT]
        val (modifiedRec, modifiedInput) = modifiedRecInput1.split[B * R, B * N]
        val (updatedRec, remain2) = remain1(param2)
        (updatedRec, (answer2 : Reals[B*R]) =>{
          val modifiedParam2 = remain2(answer2)
          (modifiedRec, modifiedParam1, modifiedParam2, loss)
        })
      }
      forgottenRunner
    }
    var param1 = nn_1.params
    var param2 = nn_2.params
    var state1 = Reals.create[Quadrupling[P1] - P1](_ =>0 )
    var state2 = Reals.create[Quadrupling[P2] - P2](_ => 0)

    val adamP1 = Adam[P1](lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8))
    val adamP2 = Adam[P2](lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8))

    Range(0, training).foreach(i => {
      val starts = Reals.create[B](_ => random.nextDouble())
      def train : (Int, Reals[B*R]) => (Reals[B*R], Reals[P1], Reals[P2], Double) = (len: Int, rec : Reals[B*R]) => {
        if (len == 0){
          (rec, Reals.create[P1](_ => 0), Reals.create[P2](_ => 0), 0)
        }else {
          val inputs: Reals[B * N] = Reals.create(b => starts(b) + len * step_rnn)
          val outputs: Reals[B * M] = Reals.create(b => starts(b) + (len + 1) * step_rnn)
          val learner: Reals[B * R] => (Reals[Out2], Reals[B * R] => (Reals[B * R], Reals[P1], Reals[P2], Double)) = forgetDependency(param1, param2, inputs, outputs)
          val (updatedRec, remain) = learner(rec)
          val (answerRec, accumGrad1, accumGrad2, lossAcc) = train(len - 1, updatedRec)
          val (outputRec, grad1, grad2, loss) = remain(answerRec)
          (outputRec, Matrix.addVec(accumGrad1, grad1, b_sc = 1.0 / toI[L]), Matrix.addVec(accumGrad2, grad2, b_sc = 1.0 / toI[L]), lossAcc + (loss / toI[B] / toI[L]))
        }
      }
      val (_, grad1, grad2, loss) = train(toI[L], Reals.create(_ => 0))
      println("loss:" + loss)
      given asmp1 : (Quadrupling[P1] - P1 + P1 =%= Quadrupling[P1]) with {}
      given asmp2 : (Quadrupling[P2] - P2 + P2 =%= Quadrupling[P2]) with {}
      val (newState1, newParam1) = adamP1.p((state1 ++ param1).asInstanceOf, grad1).split[Quadrupling[P1]-P1, P1]
      val (newState2, newParam2) = adamP2.p((state2 ++ param2).asInstanceOf, grad2).split[Quadrupling[P2] - P2, P2]
      state1 = newState1
      state2 = newState2
      param1 = newParam1
      param2 = newParam2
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



