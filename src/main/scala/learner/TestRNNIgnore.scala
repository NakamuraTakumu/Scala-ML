//package learner
//
//import com.aparapi.internal.kernel.KernelManager
//import learner.LearnerBuilder.{QuadraticErrorFA, adamFA, gradientDescentFA, identityOptimFA}
//import learner.lens.loss.QuadraticError
//import learner.lens.optimizer.{Adam, GradientDescent, Identity, Quadrupling, given_MonoidalF_Identity, given_MonoidalF_Quadrupling}
//import learner.lens.rd.RdCopy
//import learner.lens.{LensTranspose, LensUnzip, LensZip}
//import learner.utils.=%=.given
//import learner.utils.=>=.given
//import learner.utils.=>>=.given
//import learner.utils.=>>>=.given
//import learner.utils.{*, given}
//import org.jfree.chart.axis.NumberAxis
//import org.jfree.chart.plot.{PlotOrientation, XYPlot}
//import org.jfree.chart.renderer.xy.XYLineAndShapeRenderer
//import org.jfree.chart.{ChartPanel, JFreeChart}
//import org.jfree.data.xy.{XYSeries, XYSeriesCollection}
//
//import java.io.{FileInputStream, FileOutputStream, PrintStream}
//import java.nio.file.Path
//import java.nio.{ByteBuffer, DoubleBuffer}
//import java.time.LocalDateTime
//import java.time.format.DateTimeFormatter
//import java.util.Date
//import javax.swing.{JFrame, WindowConstants}
//import scala.util.Random
//
//object TestRNNIgnore extends App {
//  RNNtest()
////
////  val withoutOptim = new LearnerBuilder(QuadraticErrorFA, identityOptimFA)
////  val ignoring = Ignoring[10, 10, 10, Identity](withoutOptim)
////  val runner_ig = ignoring.runner
////  val runner_no = ignoring.runner_default
////  val param1 = Reals.create[10](_ => 1)
////  val param2 = Reals.create[10](_ => 2)
////  val input = Reals.create[10](_ => 3)
////  val modparam1 = Reals.create[10](_ => 4)
////  val modparam2 = Reals.create[10](_ => 5)
////  val modinput = Reals.create[10](_ => 6)
////  val mod2input = Reals.create[10](_ => 7)
////
////  val t_ig_1 = runner_ig(param2 ++ param1 ++ input)
////  val t_no_1 = runner_no(param2 ++ param1 ++ input)
////  println(t_ig_1._1)
////  println(t_no_1._1)
////
////  val t_ig_2 = t_ig_1._2(modparam1 ++ modinput)
////  val t_no_2 = t_no_1._2(modparam1 ++ modinput)
////  println(t_ig_2._1)
////  println(t_no_2._1)
////
////  val t_ig_3 = t_ig_2._2(modparam2 ++ mod2input)
////  val t_no_3 = t_no_2._2(modparam2 ++ mod2input)
////
////  println(t_ig_3)
////  println(t_no_3)
//
//  def RNNtest() = {
//    type N = 1
//    type M = 1
//    type R = 5//50 //regression size
//    type L = 5//25 //length of rnn
//    type B = 10//64 //batch size
//    val builder: LearnerBuilder[Quadrupling] = new LearnerBuilder(QuadraticErrorFA, adamFA(lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8)))
//    val lb = builder.Learner
//
//    def constructLearner[N <: Int : toI, M <: Int : toI, R <: Int : toI, L <: Int : toI, B <: Int : toI](): (builder.Learner[?, L * (B * N), B * M]) = {
//      val layer1: builder.Learner[?, (B * R) + (B * N), (B * M) + (B * R)] =
//        (lb(LensZip[B, R, N]()) >> lb.LrnrLayerTanhPar[B, R + N, M + R] >> lb(LensUnzip[B, M, R]()))
////      val layer12: builder.Learner[0 + (0 + (M + R + (R + N * (M + R))) + 0), B * R + (B * N), B * M + (B * R)] =
////          (lb(LensZip[B, R, N]()) >> lb.LrnrLayerTanhPar[B, R + N, M + R] >> lb(LensUnzip[B, M, R]()))
//      type P = layer1.paramT
//      given toI[P] with {
//        override def v: Int = layer1.arch.paramLength
//      }
//      //rnnの回帰部分
//      val layer1_seq: builder.Learner[?, L * (B * N), L * (B * M)] = lb.RNN[B * N, B * M, L, B * R, P](layer1)
//      //最後の系列以外の出力を削除
//      val layer2: builder.Learner[0, L * (B * M), B * M] = lb.LrnrDiscard[(L - 1) * B * M].prodWith(lb.LrnrId[B * M]).asInstanceOf
//      layer1_seq >> layer2
//    }
//
//    var rnn = constructLearner[N, M, R, L, B]()
//    val random = new Random(4729469)
//    rnn = rnn.initialize_param(random)
//    //rnn = rnn.readParams("/params/latest.params")
//    //rnn.writeParams
//    val training = 1000
//    val input_func: Double => Double = (x: Double) => Math.sin(x * Math.PI * 2d)
//    val step_rnn = 1d / 100d
//
//    val withoutOptim = new LearnerBuilder(QuadraticErrorFA, identityOptimFA)
//    val lb_o = withoutOptim.Learner
//
//    type IgnrT = (B * R) + (B * N)
//    type P1 = 0 + (M + ((R + N) * M)) + 0
//    type P2 = 0 + (R + ((R + N) * R)) + 0
//    type Out1 = B * M
//    type Out2 = B * R
//    val nn_1: withoutOptim.Learner[P1, IgnrT, Out1] = (lb_o(LensZip[B, R, N]()) >> lb_o.LrnrLayerTanhPar[B, R + N, M]).initialize_param(random)
//    val nn_2: withoutOptim.Learner[P2, IgnrT, Out2] = (lb_o(LensZip[B, R, N]()) >> lb_o.LrnrLayerTanhPar[B, R + N, R]).initialize_param(random)
////    val nn_1: builder.Learner[P1, IgnrT, Out1] = lb(LensZip[B, R, N]()) >> lb.LrnrLayerTanhPar[B, R + N, M]
////    val nn_2: builder.Learner[P2, IgnrT, Out2] = lb(LensZip[B, R, N]()) >> lb.LrnrLayerTanhPar[B, R + N, R]
//    //learnerのrunnerだが、パラメータ関連の操作は行わない
//    val runner1: Reals[P1 + IgnrT] => (Reals[Out1], Reals[Out1] => Reals[P1 + IgnrT]) = nn_1.learning_algo.runner
//    val runner2: Reals[P2 + IgnrT] => (Reals[Out2], Reals[Out2] => Reals[P2 + IgnrT]) = nn_2.learning_algo.runner
//    //val ignr: Reals[P2 + P1 + IgnrT] => (Reals[P1 + IgnrT], Reals[P1 + IgnrT] => (Reals[P2 + IgnrT], Reals[P2 + IgnrT] => Reals[P2 + P1 + IgnrT])) = Ignoring[IgnrT, P1, P2, Identity](withoutOptim).runner
//    val ignr: Reals[P2 + P1 + IgnrT] => (Reals[P1 + IgnrT], Reals[P1 + IgnrT] => (Reals[P2 + IgnrT], Reals[P2 + IgnrT] => Reals[P2 + P1 + IgnrT])) = Ignoring[IgnrT, P1, P2, Identity](withoutOptim).runner
//
//    val runner:  Reals[P2 + P1 + IgnrT] => (Reals[Out1], Reals[Out1] => (Reals[Out2], Reals[Out2] => Reals[P2 + P1 + IgnrT])) = param12input => {
//      val (param1Input, remain) = ignr(param12input)
//      val (output1, runner1_remain) = runner1(param1Input)
//      (output1, (modifiedOutput1 : Reals[Out1]) =>{
//        val (param2input, remain2) = remain(runner1_remain(modifiedOutput1))
//        val (output2, runner2_remain) = runner2(param2input)
//        (output2, (modifiedOutput2 : Reals[Out2]) => {
//          remain2(runner2_remain(modifiedOutput2))
//        })
//      })
//    }
//    val forgetDependency: (Reals[P1], Reals[P2], Reals[B * N], Reals[B * M]) => Reals[B * R] => (Reals[B*R], Reals[B * R] => (Reals[B * R], Reals[P1], Reals[P2], Double))
//      = (param1 : Reals[P1], param2 : Reals[P2], input : Reals[B*N], answer1 : Reals[B*M]) =>{
//      val forgottenRunner = (rec : Reals[B*R]) => {
//        val (output1, t2) = runner(param2 ++ param1 ++ rec ++ input)
//        val loss = QuadraticError[Out1]().loss(output1, answer1)
//        val (output2, remain1) = t2(answer1)
//        (output2, (answerRec : Reals[B*R]) => {
//          val modifiedParam21Input = remain1(answerRec)
//          val (modifiedParam2, modifiedParam1Input) = modifiedParam21Input.split[P2, P1+IgnrT]
//          val (modifiedParam1, modifiedInput) = modifiedParam1Input.split[P1, IgnrT]
//          val (modifiedRec, modifiedI) = modifiedInput.split[B*R, B*N]
//          (modifiedRec, modifiedParam1, modifiedParam2, loss)
//        })
//      }
//      forgottenRunner
//    }
//    var param1 = nn_1.params
//    var param2 = nn_2.params
//    var state1 = Reals.create[Quadrupling[P1] - P1](_ =>0 )
//    var state2 = Reals.create[Quadrupling[P2] - P2](_ => 0)
//
//    val adamP1 = Adam[P1](lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8))
//    val adamP2 = Adam[P2](lr = 0.001, beta1 = 0.9, beta2 = 0.999, delta = Math.pow(10, -8))
//
//    Range(0, training).foreach(i => {
//      val starts = Reals.create[B](_ => random.nextDouble())
//      def train : (Int, Reals[B*R]) => (Reals[B*R], Reals[P1], Reals[P2], Double) = (len: Int, rec : Reals[B*R]) => {
//        if (len == 0){
//          (rec, Reals.create[P1](_ => 0), Reals.create[P2](_ => 0), 0)
//        }else {
//          val inputs: Reals[B * N] = Reals.create(b => starts(b) + len * step_rnn)
//          val outputs: Reals[B * M] = Reals.create(b => starts(b) + (len + 1) * step_rnn)
//          val learner: Reals[B * R] => (Reals[Out2], Reals[B * R] => (Reals[B * R], Reals[P1], Reals[P2], Double)) = forgetDependency(param1, param2, inputs, outputs)
//          val (updatedRec, remain) = learner(rec)
//          val (answerRec, accumGrad1, accumGrad2, lossAcc) = train(len - 1, updatedRec)
//          val (outputRec, grad1, grad2, loss) = remain(answerRec)
//          (outputRec, Matrix.addVec(accumGrad1, grad1, b_sc = 1.0 / toI[L]), Matrix.addVec(accumGrad2, grad2, b_sc = 1.0 / toI[L]), lossAcc + (loss / toI[B] / toI[L]))
//        }
//      }
//      val (_, grad1, grad2, loss) = train(toI[L], Reals.create(_ => 0))
//      println(i +"," + loss)
//      given asmp1 : (Quadrupling[P1] - P1 + P1 =%= Quadrupling[P1]) with {}
//      given asmp2 : (Quadrupling[P2] - P2 + P2 =%= Quadrupling[P2]) with {}
//      val (newState1, newParam1) = adamP1.p((state1 ++ param1).asInstanceOf, grad1).split[Quadrupling[P1]-P1, P1]
//      val (newState2, newParam2) = adamP2.p((state2 ++ param2).asInstanceOf, grad2).split[Quadrupling[P2] - P2, P2]
//      state1 = newState1
//      state2 = newState2
//      param1 = newParam1
//      param2 = newParam2
////      println(param1)
////      println(param2)
//    })
//  }
//}
//
//

