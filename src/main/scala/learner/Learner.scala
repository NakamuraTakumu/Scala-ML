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

trait Learner[P <: Int : toI, N <: Int : toI, M <: Int : toI, T <: Learner[P, N, M, T]] extends ParaLens[P,N,M]{
  val logger = LoggerFactory.getLogger("Learner")
  def getParam : Reals[P]
  def setParam(newparam : Reals[P]) : T
  def initialize_param(random: Random): T
  def lossFunc : (Reals[M], Reals[M]) => Double

  def predict(a: Reals[N]): Reals[M] = {
    this.g(getParam, a)
  }

  def training(input: Reals[N], answer: Reals[M], times: Int): (T, Double) = {
    val starttime = System.currentTimeMillis
    val (prediction, remain) = this.action(getParam ++ input)
    val (newparams, newinput) = remain.action(answer).split[P,N]
    val endtime = System.currentTimeMillis
    val loss_d = lossFunc(prediction, answer) / toI[M]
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
    (setParam(newparams), loss_d)
  }
  def readParams(name: String): T = {
    val currentDir = System.getProperty("user.dir")
    val file = new FileInputStream(currentDir + name)
    val bytes = file.readAllBytes()
    val buffer = ByteBuffer.wrap(bytes).asDoubleBuffer()
    val doubles = new Array[Double](buffer.remaining())
    file.close()
    buffer.get(doubles)
    setParam(Reals(doubles *))
  }

  def writeParams(filename: String): Unit = {
    val currentDir = System.getProperty("user.dir")
    val file = new FileOutputStream(currentDir + "\\params\\" + filename + ".params")
    val bytes = new Array[Byte](getParam.length * java.lang.Double.BYTES)
    val buffer = ByteBuffer.wrap(bytes)
    buffer.asDoubleBuffer().put(getParam.array)
    file.write(bytes)
    file.close()
  }

  def writeParams: Unit = {
    writeParams("Param-" + getParam.length + "-" + LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd-HH-mm-ss")))
  }
}
