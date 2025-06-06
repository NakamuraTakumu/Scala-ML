package learner

import com.aparapi.internal.kernel.KernelManager
import learner.utils.*
import learner.utils.given
import learner.LearnerBuilder.{QuadraticErrorFA, adamFA, gradientDescentFA}
import learner.lens.{LensUnzip, LensZip}
import learner.lens.optimizer.{GradientDescent, given_MonoidalF_Identity}
import learner.lens.optimizer.given_MonoidalF_Quadrupling
import org.jfree.chart.axis.NumberAxis
import org.jfree.chart.plot.{PlotOrientation, XYPlot}
import org.jfree.chart.renderer.xy.XYLineAndShapeRenderer
import org.jfree.chart.{ChartPanel, JFreeChart}
import org.jfree.data.xy.{XYSeries, XYSeriesCollection}
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}

import java.io.{FileInputStream, FileOutputStream, PrintStream}
import java.nio.file.Path
import java.nio.{ByteBuffer, DoubleBuffer}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import java.util.Date
import javax.swing.{JFrame, WindowConstants}
import scala.util.Random

object TestRNN2 extends App {
  RNNtest()

  def RNNtest() = {
    type N = 1
    type M = 2
    type L = 2
    type R = 2
    type Length = 10
    type Batch = 10
    val builder = new GDLearnerBuilder(QuadraticErrorFA,QuadraticErrorFA, adamFA(lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8)))
    //val builder = new LearnerBuilder(QuadraticErrorFA, gradientDescentFA(0.01))
    val lb = builder.Learner
    val layer1: builder.GDLearner[0 + (M + R + ((R + N) * (M + R)) + 0), (Batch * R) + (Batch * N), (Batch * M) + (Batch * R)] = lb(LensZip[Batch, R, N]()) >> lb.LrnrLayerNonePar[Batch, R + N, M + R] >> lb(LensUnzip[Batch, M, R]())
    type P = layer1.paramT
    var rnn = lb.RNN[Batch * N, Batch * M, Length, Batch * R, P](layer1.asInstanceOf)
    rnn = rnn.setParam(Reals.create(_ => 1))
    val output = rnn.predict(Reals.create(_ => 1))
    val t = output.divide[Length, Batch * M]
    t.array.foreach(println)
  }
}



