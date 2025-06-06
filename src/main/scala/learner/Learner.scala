package learner

import learner.lens.{Lens, LensId, ParaLens}
import learner.lens.loss.{LossLens, QuadraticError}
import learner.lens.optimizer.{Adam, Doubling, GradientDescent, Identity, Momentum, MonoidalF, OptimizerLens, Quadrupling, given_toI_S}
import learner.lens.rd.*
import learner.utils.given
import learner.utils.{ForallInt, given_toI_*, given_toI_+, given_toI_N, *}
import org.slf4j.LoggerFactory
import learner.utils.Reals.show
import learner.utils.gpu.Activation.{None, ReLU, Tanh}
import learner.utils.toI.{indT, rec}

import java.io.{FileInputStream, FileOutputStream}
import java.nio.ByteBuffer
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.Tuple
import scala.annotation.targetName
import scala.util.Random
import scala.reflect.ClassTag

type losslens = ForallInt[({type H[A <: Int] = LossLens[A]})#H]

type optimlens[S[_ <: Int] <: Int] = ForallInt[({type H[A <: Int] = OptimizerLens[A, S]})#H]

class LearnerBuilder[S[_ <: Int] <: Int](val loss: losslens, val optim: optimlens[S])(using m: MonoidalF[S]) {
  case class Learner[P <: Int : toI, N <: Int : toI, M <: Int : toI](arch: ParaLens[P, N, M], params: Reals[S[P]], paraGen: Random => Reals[P]) extends Lens[N, M] {
    val logger = LoggerFactory.getLogger(Learner.getClass)
    type paramT = P
    type inputT = N
    type outputT = M

    def getOptimizerLens: OptimizerLens[P, S] = optim.apply[P]

    def getLossLens: ParaLens[0, M, M] = loss.apply[M].toPara

    def learning_algo: ParaLens[S[P], N, M] = (loss.apply[N].toPara >> arch >> loss.apply[M].toPara).asInstanceOf[ParaLens[P, N, M]].appendReparam(getOptimizerLens)

    def getParam: Reals[P] = getOptimizerLens.getParam(this.params)

    def setParam(p: Reals[S[P]]) = new Learner[P, N, M](arch, p, paraGen)

    def getState: Reals[S[P] - P] = getOptimizerLens.getState(this.params)

    // def >>[Q <: Int : toI, L <: Int : toI](learner: Learner[Q, M, L]): Learner[Q + P, N, L] = {
    //   Learner(this.arch.>>(learner.arch), m.mu[Q, P].apply(learner.params ++ this.params), r => learner.paraGen(r) ++ this.paraGen(r))
    // }

    def >>[Q <: Int : toI, M2 <: Int :toI, L <: Int : toI](using M2 =%= M)(learner: Learner[Q, M2, L]): Learner[Q + P, N, L] = {
      Learner(this.arch.>>(learner.arch.conversion[Q,M, L]), m.mu[Q, P].apply(learner.params ++ this.params), r => learner.paraGen(r) ++ this.paraGen(r))
    }

    def >>[Q <: Int : toI, L <: Int : toI](learner: Learner[Q, M, L]): Learner[Q + P, N, L] = {
      Learner(this.arch.>>(learner.arch.conversion[Q,M, L]), m.mu[Q, P].apply(learner.params ++ this.params), r => learner.paraGen(r) ++ this.paraGen(r))
    }


    // def parallel[B <: Int : toI]: Learner[B * P, B * N, B * M] = {
    //   Learner(this.arch.parallel[B], m.mu_n[P, B].apply(this.params.times[B]), r => SizedArray.create[B, Reals[P]](_ => this.paraGen(r)).flatten)
    // }

    def <*>[C <: Int : toI, D <: Int : toI, Q <: Int : toI](learner: Learner[Q, C, D]): Learner[P + Q, N + C, M + D] = {
      Learner(this.arch.<*>(learner.arch), m.mu[P, Q].apply(this.params ++ learner.params), r => this.paraGen(r) ++ learner.paraGen(r))
    }

    //学習前に済ませておく
    def appendReparam[Q <: Int : toI](lens: InitialParaPropagateLens[Q, P]): Learner[Q, N, M] = {
      Learner(arch.appendReparam(lens),
        (optim.apply[Q].generateInitialState() ++ lens.propagateInitialParam(getParam)).asInstanceOf[Reals[S[Q]]],
        x => lens.propagateInitialParam(paraGen(x)))
    }

    def initialize_param(random: Random): Learner[P, N, M] = {
      Learner(arch, (getOptimizerLens.generateInitialState() ++ paraGen(random)).asInstanceOf[Reals[S[P]]], paraGen)
    }

    def predict(a: Reals[N]): Reals[M] = {
      arch.g(getParam, a)
    }

    def training(input: Reals[N], answer: Reals[M], times: Int): (Learner[P, N, M], Double) = {
      val starttime = System.currentTimeMillis
      //val (newparams, newinput, prediction) = learning_algo.calc(params, input, answer)
      val (prediction, remain) = learning_algo.action(params ++ input)
      val (newparams, newinput) = remain.action(answer).split[S[P],N]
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
      val (gradparam, gradinput) = auto_diff.p(getParam.asInstanceOf[Reals[0 + P]], input, answer)
      val loss_default = loss.apply[M].loss(arch.g(getParam, input), answer)
      val numeric_grad_param = Range(0, toI[P]).map(i => {
        val patched = Reals.createSeq[P](j => {
          if (j.int == i) getParam(Idx[P](i)) + delta else getParam(j)
        })

        val loss_patched = loss.apply[M].loss(arch.g(patched, input), answer)
        (loss_patched - loss_default) / delta
      })

      val numeric_grad_input = Range(0, toI[N]).map(i => {
        val patched = Reals.createSeq[N](j => {
          if (j.int == i) input(Idx[N](i)) + delta else input(j)
        })

        val loss_patched = loss.apply[M].loss(arch.g(getParam, patched), answer)
        (loss_patched - loss_default) / delta
      })
      println("------------------------------------------------")
      println("auto_p    " + numeric_grad_param)
      println("numeric_p " + gradparam.array.toVector)
      println("------------------------------------------------")
      println("auto_i    " + numeric_grad_input)
      println("numeric_i " + gradinput.array.toVector)
      println("------------------------------------------------")
    }

    def readParams(name: String): Learner[P, N, M] = {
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

    def conversion[P2 <: Int : toI, N2 <: Int : toI, M2 <: Int : toI](using P =%= P2, N =%= N2, M =%= M2): Learner[P2, N2, M2] = this
  }

  given learnerConv[P <: Int : toI, N <: Int : toI, M <: Int : toI, P2 <: Int : toI, N2 <: Int : toI, M2 <: Int : toI](using P =%= P2, N =%= N2, M =%= M2)
  : Conversion[Learner[P, N, M], Learner[P2, N2, M2]] with
    def apply(l: Learner[P, N, M]): Learner[P2, N2, M2] = l.asInstanceOf[Learner[P2, N2, M2]]
  object Learner {
    def apply[P <: Int : toI, N <: Int : toI, M <: Int : toI, PL <: ParaLens[P, N, M]](arch: PL, paraGen: Random => Reals[P]): Learner[P, N, M] = new Learner(arch, Reals.createSeq[S[P]](_ => 0), paraGen)

    //def apply[N <: Int : toI, M <: Int : toI](arch: ParaLens[0,N,M]): Learner[0, N, M] = new Learner(arch, Reals.empty.asInstanceOf[Reals[S[0]]], _ => Reals.empty)
    def apply[N <: Int : toI, M <: Int : toI](arch: Lens[N, M]): Learner[0, N, M] = new Learner(arch.toPara, Reals.empty.asInstanceOf[Reals[S[0]]], _ => Reals.empty)

    def LrnrMultMatrixPar[B <: Int : toI, N <: Int : toI, M <: Int : toI]: Learner[N * M, B * N, B * M] =
      Learner(RdMultMatrixPar[B, N, M](), rnd => Reals[B * (N * M)](Array.fill(toI[B] * toI[N] * toI[M])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *))
        .appendReparam(RdCopy[N * M, B](true))

    def LrnrAddvec[N <: Int : toI]: Learner[N, N, N] = Learner(RdVecAdd[N](), rnd => Reals[N](Array.fill(toI[N])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *))

    def LrnrAddvecPar[B <: Int : toI, N <: Int : toI]: Learner[N, B * N, B * N] = Learner(RdVecAdd[B * N](), rnd => Reals[B * N](Array.fill(toI[B] * toI[N])(rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) *))
      .appendReparam(RdCopy[N, B](true))

    def LrnrReLU[N <: Int : toI]: Learner[0, N, N] = Learner(RdReLU[N]())

    def LrnrTanh[N <: Int : toI]: Learner[0, N, N] = Learner(RdTanh[N]())

    def LrnrId[N <: Int : toI] = Learner(LensId[N]())

    def LrnrDiscard[N <: Int : toI] = Learner(RdDiscard[N]())

    def LrnrConst[N <: Int : toI] = Learner(RdConst[N](0))

    def LrnrConst[N <: Int : toI](c: Double) = Learner(RdConst[N](c))

    def LrnrConst[N <: Int : toI](r: Reals[N]) = Learner(RdConst[N](r))

    def LrnrLayerReLUPar[B <: Int : toI, N <: Int : toI, M <: Int : toI] = Learner.LrnrMultMatrixPar[B, N, M] >> Learner.LrnrAddvecPar[B, M] >> Learner.LrnrReLU[B * M]

    def LrnrLayerTanhPar[B <: Int : toI, N <: Int : toI, M <: Int : toI] = Learner.LrnrMultMatrixPar[B, N, M] >> Learner.LrnrAddvecPar[B, M] >> Learner.LrnrTanh[B * M]

    def LrnrLayerNonePar[B <: Int : toI, N <: Int : toI, M <: Int : toI] = Learner.LrnrMultMatrixPar[B, N, M] >> Learner.LrnrAddvecPar[B, M]

    def LrnrLayerReLUPar2[B <: Int : toI, N <: Int : toI, M <: Int : toI] = Learner(RdLayerPar[B,N,M](ReLU), (rnd : Random) =>
      Reals.create[M](_ => rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) ++ Reals.create[N* M](_ => rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble))
    )
    def LrnrLayerTanhPar2[B <: Int : toI, N <: Int : toI, M <: Int : toI] = Learner(RdLayerPar[B,N,M](Tanh), (rnd : Random) =>
      Reals.create[M](_ => rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) ++ Reals.create[N* M](_ => rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble))
    )
    def LrnrLayerNonePar2[B <: Int : toI, N <: Int : toI, M <: Int : toI] = Learner(RdLayerPar[B, N, M](None), (rnd: Random) =>
      Reals.create[M](_ => rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble)) ++ Reals.create[N * M](_ => rnd.nextGaussian() * Math.sqrt(2 / toI[N].toDouble))
    )
    def RNN[N <: Int : toI, M <: Int : toI, Length <: Int : toI, R <: Int : toI, P <: Int : toI](nn: Learner[P, R + N, M + R]): Learner[P, Length * N, Length * M] = {
      type rnnT[I <: Int] = Learner[I * P, R + (I * N), (I * M) + R]
      val recRNN: rnnT[Length] = toI.rec[Length, rnnT](LrnrId[R], new indT[rnnT] {
        override def apply[I <: Int : toI]: rnnT[I] => rnnT[I + 1] = x => {
          val t: Learner[I * P, R + ((I + 1) * N), I * M + (R + N)] = x.<*>(LrnrId[N])
          val t2: Learner[P, I * M + (R + N), ((I + 1) * M) + R] = LrnrId[I * M].<*>(nn)
          given (P + I * P =%= (I + 1) * P) with {} //We suppose this equation because the parameter type becomes 1 + P, not P + 1, through the following composition.
          val rnn: Learner[(I + 1) * P, R + ((I + 1) * N), ((I + 1) * M) + R] = (t >> t2)
          rnn
        }
      })
      val paramShared: Learner[P, R + (Length * N), Length * M + R] = recRNN.appendReparam(RdCopy[P, Length])
      val rnnStart: Learner[0, (Length * N), R + (Length * N)] = LrnrConst[R].<*>(LrnrId[Length * N])
      val rnnEnd: Learner[0, (Length * M) + R, Length * M] = LrnrId[Length * M].<*>(LrnrDiscard[R])
      (rnnStart >> paramShared >> rnnEnd)
    }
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
      override def getParam(p: Reals[A]): Reals[A] = p

      override def getState(p: Reals[A]): Reals[A - A] = Reals.empty.asInstanceOf

      override def generateInitialState(): Reals[A - A] = Reals.empty.asInstanceOf

      override def g(a: Reals[A]): Reals[A] = a

      override def p(a: Reals[A], b: Reals[A]): Reals[A] = b
    }
  }

  def momentumFA(lr: Double, gamma: Double): optimlens[Doubling] = new optimlens[Doubling] {
    override def apply[A <: Int : toI]: OptimizerLens[A, Doubling] = Momentum(lr, gamma)
  }

  def adamFA(lr: Double = 0.001, beta1: Double = 0.9, beta2: Double = 0.999, delta: Double = Math.pow(10, -8)): optimlens[Quadrupling] = new optimlens[Quadrupling] {
    override def apply[A <: Int : toI]: OptimizerLens[A, Quadrupling] = Adam(lr, beta1, beta2, delta)
  }
}