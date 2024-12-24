package learner

import learner.lens.{Lens, LensId, ParaLens}
import learner.lens.loss.{LossLens, QuadraticError}
import learner.lens.optimizer.{Adam, Doubling, GradientDescent, Identity, Momentum, MonoidalF, OptimizerLens, Quadrupling, given_toI_S}
import learner.lens.rd.*
import learner.utils.=>>>=.given
import learner.utils.=>>=.given
import learner.utils.=>=.given
import learner.utils.=%=.given
import learner.utils.{ForallInt, given_toI_*, given_toI_+, given_toI_N, *}
import org.slf4j.LoggerFactory
import learner.utils.Reals.show
import learner.utils.toI.{indT, rec}

import java.io.{FileInputStream, FileOutputStream}
import java.nio.ByteBuffer
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.Tuple
import scala.annotation.targetName
import scala.compiletime.ops.int
import scala.util.Random

type losslens = ForallInt[({type H[A <: Int] = LossLens[A]})#H]

type optimlens[S[_ <: Int] <: Int] = ForallInt[({type H[A <: Int] = OptimizerLens[A, S]})#H]

class LearnerBuilder[S[_ <: Int] <: Int](val loss: losslens, val optim: optimlens[S])(using m: MonoidalF[S]) {
  class Learner[N <: Int : toI, M <: Int : toI][(val arch: ParaLens[_, N, M], val params: Reals[S[arch.paramT]], val paraGen: Random => Reals[arch.paramT]) extends Lens[N, M] {
    val logger = LoggerFactory.getLogger(Learner.getClass)
    type paramT = arch.paramT
    type P = arch.paramT
    type inputT = N
    type outputT = M

    given toI[P] with {
      override def v: Int = arch.paramLength
    }

    def getOptimizerLens: OptimizerLens[P, S] = optim.apply[P]

    def getLossLens: ParaLens[0, M, M] = loss.apply[M].toPara

    def learning_algo: ParaLens[S[P], N, M] = (loss.apply[N].toPara >> arch >> loss.apply[M].toPara).asInstanceOf[ParaLens[P, N, M]].appendReparam(getOptimizerLens)

    def getParam: Reals[P] = getOptimizerLens.getParam(this.params)

    def setParam(p: Reals[S[P]]) = new Learner[N, M](arch, p, paraGen)

    def getState: Reals[S[P] - P] = getOptimizerLens.getState(this.params)

    def >>[Q <: Int : toI, L <: Int : toI](learner: Learner[M, L])(using toI[learner.paramT]): Learner[N, L] = {
      Learner[N,L](this.arch.>>(learner.arch), m.mu[learner.paramT, P].apply(learner.params ++ this.params), (r : Random) => learner.paraGen(r) ++ this.paraGen(r))
    }

    def parallel[B <: Int : toI]: Learner[B * N, B * M] = {
      Learner(this.arch.parallel[B], m.mu_n[P, B].apply(this.params.times[B]), r => SizedArray.create[B, Reals[P]](_ => this.paraGen(r)).flatten)
    }

    def prodWith[C <: Int : toI, D <: Int : toI, Q <: Int : toI](learner: Learner[C, D]): Learner[N + C, M + D] = {
      Learner(this.arch.prodWith(learner.arch), m.mu[P, Q].apply(this.params ++ learner.params), r => this.paraGen(r) ++ learner.paraGen(r))
    }

    //学習前に済ませておく
    def appendReparam[Q <: Int : toI](lens: InitialParaPropagateLens[Q, P]): Learner[N, M] = {
      Learner(arch.appendReparam(lens),
        (optim.apply[Q].generateInitialState() ++ lens.propagateInitialParam(getParam)).asInstanceOf[Reals[S[Q]]],
        x => lens.propagateInitialParam(paraGen(x)))
    }

    def initialize_param(random: Random): Learner[N, M] = {
      Learner(arch, (getOptimizerLens.generateInitialState() ++ paraGen(random)).asInstanceOf[Reals[S[P]]], paraGen)
    }

    def predict(a: Reals[N]): Reals[M] = {
      arch.g(getParam, a)
    }

    def training(input: Reals[N], answer: Reals[M], times: Int): (Learner[N, M], Double) = {
      val starttime = System.currentTimeMillis
      //val (newparams, newinput, prediction) = learning_algo.calc(params, input, answer)
      val (prediction, remain) = learning_algo.runner(params, input)
      val (newparams, newinput) = remain.apply(answer)
      val endtime = System.currentTimeMillis
      val loss_d = loss.apply[M].loss(prediction, answer) / toI[M]
      new Thread() {
        override def run(): Unit = {
          logger.info("------------------------------------------------")
          logger.info("Times:" + times)
          logger.info("TrainingTime:" + (endtime - starttime))
          logger.info("Loss:" + loss_d)
          //          logger.info("Input :" + input.show)
          //          logger.info("Output:" + prediction.show)
          //          logger.info("Answer:" + answer.show)
          //          logger.info("Params:" + getParam.show)
          //          optim.apply[P].showDebug(logger, params)
          logger.info("------------------------------------------------")
          writeParams("latest")
        }
      }.start()
      (Learner(this.arch, newparams, paraGen), loss_d)
    }

    override def g(a: Reals[N]): Reals[M] = learning_algo.g(params, a)

    override def p(a: Reals[N], b: Reals[M]): Reals[N] = {
      val output = learning_algo.p(params, a, b)
      output._2
    }

    def testAutomaticDiff(delta: Double, input: Reals[N], answer: Reals[M]): Unit = {
      val auto_diff = arch >> loss.apply[M].toPara
      val grad = auto_diff.p(getParam.asInstanceOf[Reals[0 + P]], input, answer)._1
      val loss_default = loss.apply[M].loss(arch.g(getParam, input), answer)
      val numeric_grad = Range(0, toI[P]).map(i => {
        val patched = Reals.createSeq[P](j => {
          if (j == i) getParam(i) + delta else getParam(j)
        })

        val loss_patched = loss.apply[M].loss(arch.g(patched, input), answer)
        (loss_patched - loss_default) / delta
      })
      println("------------------------------------------------")
      println("auto   " + grad)
      println("numeric" + numeric_grad)
      println("------------------------------------------------")

    }

    def readParams(name: String): Learner[N, M] = {
      val currentDir = System.getProperty("user.dir")
      val file = new FileInputStream(currentDir + name)
      val bytes = file.readAllBytes()
      val buffer = ByteBuffer.wrap(bytes).asDoubleBuffer()
      val doubles = new Array[Double](buffer.remaining())
      file.close()
      buffer.get(doubles)
      Learner(arch, Reals(doubles *), paraGen)
    }

    def writeParams(filename: String): Unit = {
      val currentDir = System.getProperty("user.dir")
      val file = new FileOutputStream(currentDir + "\\params\\" + filename + ".params")
      val bytes = new Array[Byte](params.length * java.lang.Double.BYTES)
      val buffer = ByteBuffer.wrap(bytes)
      buffer.asDoubleBuffer().put(params.array)
      file.write(bytes)
      file.close()
    }

    def writeParams: Unit = {
      writeParams("Param-" + params.length + "-" + LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd-HH-mm-ss")))
    }

    def conversion[N2 <: Int : toI, M2 <: Int : toI](using N =%= N2, M =%= M2): Learner[N2, M2] = this
  }

  given learnerConv[N <: Int : toI, M <: Int : toI, N2 <: Int : toI, M2 <: Int : toI](using N =%= N2, M =%= M2)
  : Conversion[Learner[N, M], Learner[N2, M2]] with
    def apply(l: Learner[N, M]): Learner[N2, M2] = l.asInstanceOf[Learner[N2, M2]]
  object Learner {
    def apply[N <: Int : toI, M <: Int : toI](arch: ParaLens[_, N, M], paraGen: Random => Reals[arch.paramT]): Learner[N, M] = new Learner(arch, Reals.createSeq[S[arch.paramT]](_ => 0), paraGen)

    //def apply[N <: Int : toI, M <: Int : toI](arch: ParaLens[0,N,M]): Learner[0, N, M] = new Learner(arch, Reals.empty.asInstanceOf[Reals[S[0]]], _ => Reals.empty)
    def obv[N <: Int : toI, M <: Int : toI](arch: Lens[N, M]): Learner[N, M] = new Learner(arch.toPara, Reals.empty.asInstanceOf[Reals[S[0]]], _ => Reals.empty)

    def LrnrMultMatrixPar[B <: Int : toI, N <: Int : toI, M <: Int : toI]: Learner[B * N, B * M] =
      Learner(RdMultMatrixPar[B, N, M](), rnd => Reals[B * (N * M)](Array.fill(toI[B] * toI[N] * toI[M])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *))
        .appendReparam(RdCopy[N * M, B](true))

    def LrnrAddvec[N <: Int : toI]: Learner[N, N] = Learner(RdVecAdd[N](), rnd => Reals[N](Array.fill(toI[N])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *))

    def LrnrAddvecPar[B <: Int : toI, N <: Int : toI]: Learner[B * N, B * N] = Learner(RdVecAdd[B * N](), rnd => Reals[B * N](Array.fill(toI[B] * toI[N])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *))
      .appendReparam(RdCopy[N, B](true))

    def LrnrReLU[N <: Int : toI]: Learner[N, N] = Learner(RdReLU[N]())

    def LrnrTanh[N <: Int : toI]: Learner[N, N] = Learner(RdTanh[N]())

    def LrnrId[N <: Int : toI] = Learner(LensId[N]())

    def LrnrDiscard[N <: Int : toI] = Learner(RdDiscard[N]())

    def LrnrConst[N <: Int : toI] = Learner(RdConst[N](0))

    def LrnrConst[N <: Int : toI](c: Double) = Learner(RdConst[N](c))

    def LrnrConst[N <: Int : toI](r: Reals[N]) = Learner(RdConst[N](r))

    def LrnrLayerReLUPar[B <: Int : toI, N <: Int : toI, M <: Int : toI] = Learner.LrnrMultMatrixPar[B, N, M] >> Learner.LrnrAddvecPar[B, M] >> Learner.LrnrReLU[B * M]

    def LrnrLayerTanhPar[B <: Int : toI, N <: Int : toI, M <: Int : toI] = Learner.LrnrMultMatrixPar[B, N, M] >> Learner.LrnrAddvecPar[B, M] >> Learner.LrnrTanh[B * M]

    def LrnrLayerNonePar[B <: Int : toI, N <: Int : toI, M <: Int : toI] = Learner.LrnrMultMatrixPar[B, N, M] >> Learner.LrnrAddvecPar[B, M]


//    def RNN[N <: Int : toI, M <: Int : toI, Length <: Int : toI, R <: Int : toI, P <: Int : toI](nn: Learner[P, R + N, M + R]): Learner[P, Length * N, Length * M] = {
//      type rnnT[I <: Int] = Learner[I * P, R + (I * N), (I * M) + R]
//      val recRNN: rnnT[Length] = toI.rec[Length, rnnT](LrnrId[R], new indT[rnnT] {
//        override def apply[I <: Int : toI]: rnnT[I] => rnnT[int.S[I]] = x => {
//          val t: Learner[I * P, R + (int.S[I] * N), I * M + (R + N)] = x.prodWith(LrnrId[N]).asInstanceOf
//          val t2: Learner[P, I * M + (R + N), I * M + (M + R)] = LrnrId[I * M].prodWith(nn)
//          val rnn: Learner[int.S[I] * P, R + (int.S[I] * N), (int.S[I] * M) + R] = (t >> t2).asInstanceOf
//          rnn
//        }
//      })
//      val paramShared: Learner[P, R + (Length * N), Length * M + R] = recRNN.appendReparam(RdCopy[P, Length])
//      val rnnStart: Learner[0, (Length * N), R + (Length * N)] = LrnrConst[R].prodWith(LrnrId[Length * N]).asInstanceOf
//      val rnnEnd: Learner[0, (Length * M) + R, Length * N] = LrnrId[Length * M].prodWith(LrnrDiscard[R]).asInstanceOf
//      (rnnStart >> paramShared >> rnnEnd).asInstanceOf[Learner[P, Length * N, Length * M]]
//    }
  }
}

object LearnerBuilder {
  def QuadraticErrorFA: losslens = new losslens {
    override def apply[A <: Int : toI]: LossLens[A] = QuadraticError[A]()
  }

  def gradientDescentFA(lr: Double): optimlens[Identity] = new optimlens[Identity] {
    override def apply[A <: Int : toI]: OptimizerLens[A, Identity] = GradientDescent(lr)
  }

  def identityOptimFA: optimlens[Identity] = new optimlens[Identity] {
    import learner.lens.optimizer.given_MonoidalF_Identity
    override def apply[A <: Int : toI]: OptimizerLens[A, Identity] = new OptimizerLens[A, Identity]{
      override def getParam(p: Reals[Identity[A]]): Reals[A] = p

      override def getState(p: Reals[Identity[A]]): Reals[Identity[A] - A] = Reals.empty.asInstanceOf

      override def generateInitialState(): Reals[Identity[A] - A] = Reals.create(_ => 0).asInstanceOf

      override def g(a: Reals[Identity[A]]): Reals[A] = a

      override def p(a: Reals[Identity[A]], b: Reals[A]): Reals[Identity[A]] = b
    }
  }

  def momentumFA(lr: Double, gamma: Double): optimlens[Doubling] = new optimlens[Doubling] {
    override def apply[A <: Int : toI]: OptimizerLens[A, Doubling] = Momentum(lr, gamma)
  }

  def adamFA(lr: Double = 0.001, beta1: Double = 0.9, beta2: Double = 0.999, delta: Double = Math.pow(10, -8)): optimlens[Quadrupling] = new optimlens[Quadrupling] {
    override def apply[A <: Int : toI]: OptimizerLens[A, Quadrupling] = Adam(lr, beta1, beta2, delta)
  }
}