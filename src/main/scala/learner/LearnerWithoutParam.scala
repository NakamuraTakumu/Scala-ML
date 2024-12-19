//package learner
//
//import learner.lens.loss.{LossLens, QuadraticError}
//import learner.lens.optimizer.*
//import learner.lens.rd.*
//import learner.lens.{Lens, LensId, ParaLens}
//import learner.optimizer.{Adam, Quadrupling}
//import learner.utils.Reals.show
//import learner.utils.*
//import org.slf4j.LoggerFactory
//
//import java.io.{FileInputStream, FileOutputStream}
//import java.nio.ByteBuffer
//import java.time.LocalDateTime
//import java.time.format.DateTimeFormatter
//import scala.Tuple
//import scala.annotation.targetName
//import scala.util.Random
//
//type losslens = ForallInt[({type H[A <: Int] = LossLens[A]})#H]
//
//type optimlens[S[_ <: Int] <: Int] = ForallInt[({type H[A <: Int] = OptimizerLens[A, S]})#H]
//
//class LearnerBuilder2[S[_ <: Int] <: Int](val loss: losslens, val optim: optimlens[S])(using m: MonoidalF[S]) {
//  case class Learner2[N <: Int : toI, M <: Int : toI](arch: ParaLens[_ <: Int, N, M])(using val plen : toI[arch.paramT])(val params: Reals[S[arch.paramT]], val paraGen: Random => Reals[arch.paramT]) extends Lens[N, M] {
//    val logger = LoggerFactory.getLogger(Learner.getClass)
//    type P = arch.paramT
//    type inputT = N
//    type outputT = M
//
//    def getOptimizerLens: OptimizerLens[P, S] = optim.apply[P]
//
//    def getLossLens: ParaLens[0, M, M] = loss.apply[M].toPara
//
//    def learning_algo: ParaLens[S[P], N, M] = (loss.apply[N].toPara >> arch >> loss.apply[M].toPara).conversion.appendReparam(getOptimizerLens)
//
//    def getParam: Reals[P] = getOptimizerLens.getParam(this.params)
//
//    def setParam(p: Reals[S[P]]) = new Learner2[N, M](arch)(p, paraGen)
//
//    def getState: Reals[S[P] - P] = getOptimizerLens.getState(this.params)
//
//    def >>[Q <: Int : toI, L <: Int : toI](learner: Learner2[M, L]): Learner2[N, L] = {
//      given toI[learner.P] with
//        override def v: Int = learner.plen.v
//      Learner(this.arch.>>(learner.arch))(m.mu_inv.apply(learner.params ++ this.params), r => learner.paraGen(r) ++ this.paraGen(r))
//    }
//
//    def prodWith[C <: Int : toI, D <: Int : toI, Q <: Int : toI](learner: Learner2[C, D]): Learner2[N + C, M + D] = {
//      given toI[learner.P] with
//        override def v: Int = learner.plen.v
//      Learner(this.arch.prodWith(learner.arch))(m.mu_inv.apply(this.params ++ learner.params), r => this.paraGen(r) ++ learner.paraGen(r))
//    }
//
//    def prodWithSeq[C <: Int : toI, D <: Int : toI, Q <: Int : toI](learner: Learner2[C, D]): Learner2[N + C, M + D] = {
//      given toI[learner.P] with
//        override def v: Int = learner.plen.v
//      Learner(this.arch.prodWithSeq(learner.arch))(m.mu_inv.apply(this.params ++ learner.params), r => this.paraGen(r) ++ learner.paraGen(r))
//    }
//
//    //学習前に済ませておく
//    def appendReparam[Q <: Int : toI](lens: InitialParaPropagateLens[Q, P]): Learner2[N, M] = {
//      Learner(arch.appendReparam(lens))(
//        (optim.apply[Q].generateInitialState() ++ lens.propagateInitialParam(getParam)).conversion,
//        x => lens.propagateInitialParam(paraGen(x)))
//    }
//
//    def initialize_param(random: Random): Learner2[N, M] = {
//      Learner(arch)(getOptimizerLens.generateInitialState() ++ paraGen(random), paraGen)
//    }
//
//    def predict(a: Reals[N]): Reals[M] = {
//      arch.g(getParam, a)
//    }
//
//    def training(input: Reals[N], answer: Reals[M], times: Int): (Learner2[N, M], Double) = {
//      val starttime = System.currentTimeMillis
//      val (newparams, newinput, prediction) = learning_algo.calc(params, input, answer)
//      val endtime = System.currentTimeMillis
//      val loss_d = loss.apply[M].loss(prediction, answer) / toI[M]
//      new Thread() {
//        override def run(): Unit = {
//          logger.info("------------------------------------------------")
//          logger.info("Times:" + times)
//          logger.info("TrainingTime:" + (endtime - starttime))
//          logger.info("Loss:" + loss_d)
//          logger.info("Input :" + input.show)
//          logger.info("Output:" + prediction.show)
//          logger.info("Answer:" + answer.show)
//          logger.info("Params:" + getParam.show)
//          optim.apply[P].showDebug(logger, params)
//          logger.info("------------------------------------------------")
//          writeParams("latest")
//        }
//      }.start()
//      (Learner(this.arch)(newparams, paraGen), loss_d)
//    }
//
//    override def g(a: Reals[N]): Reals[M] = learning_algo.g(params, a)
//
//    override def p(a: Reals[N], b: Reals[M]): Reals[N] = {
//      val output = learning_algo.p(params, a, b)
//      output._2
//    }
//
//    def testAutomaticDiff(delta: Double, input: Reals[N], answer: Reals[M]): Unit = {
//      val auto_diff = arch >> loss.apply[M].toPara
//      val grad = auto_diff.p(getParam.conversion, input, answer)._1
//      val loss_default = loss.apply[M].loss(arch.g(getParam, input), answer)
//      val numeric_grad = Range(0, toI[P]).map(i => {
//        val patched = Reals.createSeq[P](j => {
//          if (j == i) getParam(i) + delta else getParam(j)
//        })
//
//        val loss_patched = loss.apply[M].loss(arch.g(patched, input), answer)
//        (loss_patched - loss_default) / delta
//      })
//      println("------------------------------------------------")
//      println("auto   " + grad)
//      println("numeric" + numeric_grad)
//      println("------------------------------------------------")
//
//    }
//
//    def readParams(name: String): Learner[N, M] = {
//      val currentDir = System.getProperty("user.dir")
//      val file = new FileInputStream(currentDir + name)
//      val bytes = file.readAllBytes()
//      val buffer = ByteBuffer.wrap(bytes).asDoubleBuffer()
//      val doubles = new Array[Double](buffer.remaining())
//      file.close()
//      buffer.get(doubles)
//      Learner(arch, Reals(doubles *), paraGen)
//    }
//
//    //    def writeParams(filename: String): Unit = {
//    //      val currentDir = System.getProperty("user.dir")
//    //      val file = new FileOutputStream(currentDir + "\\params\\" + filename + ".params")
//    //      val bytes = new Array[Byte](params.length * java.lang.Double.BYTES)
//    //      val buffer = ByteBuffer.wrap(bytes)
//    //      buffer.asDoubleBuffer().put(params.array)
//    //      file.write(bytes)
//    //      file.close()
//    //    }
//
//    def writeParams(filename: String): Unit = {
//      val currentDir = System.getProperty("user.dir")
//      val file = new FileOutputStream(currentDir + "\\params\\" + filename + ".params")
//      val bytes = new Array[Byte](params.length * java.lang.Double.BYTES)
//      val buffer = ByteBuffer.wrap(bytes)
//      buffer.asDoubleBuffer().put(params.array)
//      file.write(bytes)
//      file.close()
//    }
//
//    def writeParams: Unit = {
//      writeParams("Param-" + params.length + "-" + LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd-HH-mm-ss")))
//    }
//    
//    //def conversion[P2 <: Int : toI, N2 <: Int : toI, M2 <: Int : toI](using Trans[P] =:= Trans[P2], Trans[N] =:= Trans[N2], Trans[M] =:= Trans[M2]): Learner[N2, M2] = this
//  }
//
////  given learnerConv[P <: Int : toI, N <: Int : toI, M <: Int : toI,P2 <: Int : toI, N2 <: Int : toI, M2 <: Int : toI](using Trans[P] =:= Trans[P2], Trans[N] =:= Trans[N2], Trans[M] =:= Trans[M2])
////    : Conversion[Learner[P,N,M], Learner[P2,N2,M2]] with
////    def apply(l : Learner[P,N,M]): Learner[P2,N2,M2] = l.asInstanceOf[Learner[P2,N2,M2]]
////  
//  object Learner {
//    def apply[P <: Int : toI, N <: Int : toI, M <: Int : toI, PL <: ParaLens[P, N, M]](arch: PL, paraGen: Random => Reals[P]): Learner[N, M] = new Learner(arch)(Reals.createSeq[S[P]](_ => 0), paraGen)
//
//    def apply[N <: Int : toI, M <: Int : toI, PL <: Lens[N, M]](arch: PL): Learner[N, M] = new Learner(arch)(Reals.empty.asInstanceOf[Reals[S[0]]], _ => Reals.empty)
//
//    def LrnrMultMatrixPar[B <: Int : toI, N <: Int : toI, M <: Int : toI]: Learner[B * N, B * M] =
//      Learner(RdMultMatrixPar[B, N, M](), rnd => Reals[B * (N * M)](Array.fill(toI[B] * toI[N] * toI[M])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *))
//        .appendReparam(RdCopy[N * M, B](true))
//
//    def LrnrAddvec[N <: Int : toI]: Learner[N, N, N] = Learner(RdVecAdd[N](), rnd => Reals[N](Array.fill(toI[N])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *))
//
//    def LrnrAddvecPar[B <: Int : toI, N <: Int : toI]: Learner[N, B * N, B * N] = Learner(RdVecAdd[B * N](), rnd => Reals[B * N](Array.fill(toI[B] * toI[N])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *))
//      .appendReparam(RdCopy[N, B](true))
//
//    def LrnrReLU[N <: Int : toI]: Learner[0, N, N] = Learner(RdReLU[N]())
//
//    def LrnrTanh[N <: Int : toI]: Learner[0, N, N] = Learner(RdTanh[N]())
//
//    def LrnrId[N <: Int : toI]: Learner[0, N, N] = Learner(LensId[N]())
//
//    def LrnrDiscard[N <: Int : toI]: Learner[0, N, 0] = Learner(RdDiscard[N]())
//
//    def LrnrConst[N <: Int : toI]: Learner[0, 0, N] = Learner(RdConst[N](0))
//
//    def LrnrConst[N <: Int : toI](c: Double): Learner[0, 0, N] = Learner(RdConst[N](c))
//
//    def LrnrConst[N <: Int : toI](r: Reals[N]): Learner[0, 0, N] = Learner(RdConst[N](r))
//
//    def LrnrLayerReLUPar[B <: Int : toI, N <: Int : toI, M <: Int : toI]: Learner[M + (N * M), B * N, B * M] = 
//      (Learner.LrnrMultMatrixPar[B, N, M] >> Learner.LrnrAddvecPar[B, M] >> Learner.LrnrReLU[B * M]).conversion
//
//    def LrnrLayerTanhPar[B <: Int : toI, N <: Int : toI, M <: Int : toI]: Learner[M + (N * M), B * N, B * M] = 
//      (Learner.LrnrMultMatrixPar[B, N, M] >> Learner.LrnrAddvecPar[B, M] >> Learner.LrnrTanh[B * M]).conversion
//
//    def LrnrLayerNonePar[B <: Int : toI, N <: Int : toI, M <: Int : toI]: Learner[M + (N * M), B * N, B * M] = 
//      Learner.LrnrMultMatrixPar[B, N, M] >> Learner.LrnrAddvecPar[B, M]
//
//    def RNNSeq[N <: Int, M <: Int, L <: Int, R <: Int, I <: Int, P <: Int](layer: Learner[P, R + N, M + R])(using toI[N], toI[M], toI[L], toI[R], toI[I], toI[P])
//    : Learner[P, (L - I) * M + (R + N + ((I - 1) * N)),
//      (L - I) * M + (M + R + ((I - 1) * N))] = {
//      val output = LrnrId[M * (L - I)].prodWithSeq(layer.prodWithSeq(LrnrId[N * (I - 1)]))
//      output.asInstanceOf[Learner[P, (L - I) * M + (R + N + ((I - 1) * N)), (L - I) * M + (M + R + ((I - 1) * N))]]
//    }
//
//    def RNNRec[N <: Int, M <: Int, L <: Int, R <: Int, I <: Int, P <: Int](layer: Learner[P, R + N, M + R])(using toI[N], toI[M], toI[L], toI[R], toI[I], toI[P])
//    : Learner[I * P, ((L - I) * M) + R + (I * N), (L * M) + R] = {
//      toI[I] match
//        case 0 => LrnrId[L * M + R].asInstanceOf[Learner[I * P, (L - I) * M + R + I * N, L * M + R]]
//        case _ =>
//          val t1: Learner[P, (L - I) * M + (R + N + ((I - 1) * N)), (L - I) * M + (M + R + ((I - 1) * N))] = RNNSeq[N, M, L, R, I, P](layer)
//          val t2: Learner[(I - 1) * P, ((L - (I - 1)) * M) + R + ((I - 1) * N), (L * M) + R] = RNNRec[N, M, L, R, I - 1, P](layer)
//          val t1p = t1.asInstanceOf[Learner[P, (L - I) * M + (R + N + ((I - 1) * N)), ((L - (I - 1)) * M) + R + ((I - 1) * N)]]
//          (t1p >> t2).asInstanceOf[Learner[I * P, ((L - I) * M) + R + (I * N), (L * M) + R]]
//    }
//
//    def LrnrRNN[N <: Int : toI, M <: Int : toI, Length <: Int : toI, R <: Int : toI, P <: Int : toI](nn: Learner[P, R + N, M + R]): Learner[P, Length * N, Length * M] = {
//      val nnStart: Learner[0, Length * N, R + (Length * N)] = LrnrConst[R](0).prodWithSeq(LrnrId[Length * N]).conversion
//      val nnEnd: Learner[0, Length * M + R, Length * M] = LrnrId[Length * M].prodWithSeq(LrnrDiscard[R]).conversion
//      val rnn : Learner[Length * P, R + (Length * N), Length * M + R] = RNNRec[N, M, Length, R, Length, P](nn).conversion
//      
//      val rnn2 = (nnStart >> rnn >> nnEnd).asInstanceOf[Learner[Length * P, Length * N, Length * M]]
//      rnn2.appendReparam(RdCopy[P, Length])
//    }
//  }
//}
//
//object LearnerBuilder {
//
//  def QuadraticErrorFA: losslens = new losslens {
//    override def apply[A <: Int : toI]: LossLens[A] = QuadraticError[A]()
//  }
//
//  def gradientDescentFA(lr: Double): optimlens[Identity] = new optimlens[Identity] {
//    override def apply[A <: Int : toI]: OptimizerLens[A, Identity] = GradientDescent(lr)
//  }
//
//  def momentumFA(lr: Double, gamma: Double): optimlens[Doubling] = new optimlens[Doubling] {
//    override def apply[A <: Int : toI]: OptimizerLens[A, Doubling] = Momentum(lr, gamma)
//  }
//
//  def adamFA(lr: Double = 0.001, beta1: Double = 0.9, beta2: Double = 0.999, delta: Double = Math.pow(10, -8)): optimlens[Quadrupling] = new optimlens[Quadrupling] {
//    override def apply[A <: Int : toI]: OptimizerLens[A, Quadrupling] = Adam(lr, beta1, beta2, delta)
//  }
//}