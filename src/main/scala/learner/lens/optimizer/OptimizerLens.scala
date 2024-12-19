package learner.lens.optimizer

import learner.lens.Lens
import learner.utils.*
import learner.utils.=>>>=.given
import learner.utils.=>>=.given
import learner.utils.=>=.given
import learner.utils.=%=.given
import org.slf4j.Logger
import learner.utils.{given_toI_*, given_toI_+, given_toI_N}


trait OptimizerLens[P <: Int : toI, S[_ <: Int] <: Int](using m: MonoidalF[S]) extends Lens[S[P], P] {
  given [N <: Int : toI](using m: MonoidalF[S]): toI[S[N]] with
    def v = m.mapLiteralVal[N](toI[N])

  def getParam(p: Reals[S[P]]): Reals[P]

  def getState(p: Reals[S[P]]): Reals[S[P] - P]

  def generateInitialState(): Reals[S[P] - P]

  def showDebug(logger: Logger, p: Reals[S[P]]): Unit = {}
}

trait MonoidalF[S[_ <: Int] <: Int] {
  def mapLiteralVal[N <: Int : toI](x: Int): Int

  def mu[N <: Int : toI, M <: Int : toI]: Reals[S[N] + S[M]] => Reals[S[N + M]]

  def mu_inv[N <: Int : toI, M <: Int : toI]: Reals[S[N + M]] => Reals[S[N] + S[M]]

  def eta: Reals[0] => Reals[S[0]]

  def eta_inv: Reals[S[0]] => Reals[0]

  def mu_n[N <: Int : toI, B <: Int : toI]: Reals[B * S[N]] => Reals[S[B * N]]

  def mu_inv_n[N <: Int : toI, B <: Int : toI]: Reals[S[B * N]] => Reals[B * S[N]]
}

given [N <: Int : toI, S[_ <: Int] <: Int](using m: MonoidalF[S]): toI[S[N]] with
  def v = m.mapLiteralVal[N](toI[N])


type Identity[P <: Int] = P

given MonoidalF[Identity] with {
  def mapLiteralVal[N <: Int : toI](x: Int): Int = x

  def mu[N <: Int : toI, M <: Int : toI]: Reals[N + M] => Reals[N + M] = x => x

  def mu_inv[N <: Int : toI, M <: Int : toI]: Reals[N + M] => Reals[N + M] = x => x

  override def eta: Reals[0] => Reals[0] = x => x

  override def eta_inv: Reals[0] => Reals[0] = x => x

  override def mu_n[N <: Int : toI, B <: Int : toI]: Reals[B * N] => Reals[B * N] = x => x

  override def mu_inv_n[N <: Int : toI, B <: Int : toI]: Reals[B * N] => Reals[B * N] = x => x
}

type Doubling[P <: Int] = 2 * P

given MonoidalF[Doubling] with {
  override def mapLiteralVal[N <: Int : toI](x: Int): Int = 2 * x

  override def mu_n[N <: Int : toI, B <: Int : toI]: Reals[B * (2 * N)] => Reals[2 * (B * N)] = x => x.divide[B * 2, N].transpose[B, 2].flatten[N, Double].conversion

  override def mu_inv_n[N <: Int : toI, B <: Int : toI]: Reals[2 * (B * N)] => Reals[B * (2 * N)] = x => x.divide[2 * B, N].transpose[2, B].flatten[N, Double].conversion

  override def mu[N <: Int : toI, M <: Int : toI]: Reals[Doubling[N] + Doubling[M]] => Reals[Doubling[N + M]] = x => {
    x.zip[N, M, 2]
  }

  override def mu_inv[N <: Int : toI, M <: Int : toI]: Reals[Doubling[N + M]] => Reals[Doubling[N] + Doubling[M]] = x => {
    x.unzip[N, M, 2]
  }

  override def eta: Reals[0] => Reals[Doubling[0]] = x => x.conversion

  override def eta_inv: Reals[Doubling[0]] => Reals[0] = x => x.conversion
}

type Quadrupling[P <: Int] = 4 * P

given MonoidalF[Quadrupling] with {
  override def mapLiteralVal[N <: Int : toI](x: Int): Int = 4 * x

  override def mu_n[N <: Int : toI, B <: Int : toI]: Reals[B * (4 * N)] => Reals[4 * (B * N)] = x => x.divide[B * 4, N].transpose[B, 4].flatten[N, Double].conversion

  override def mu_inv_n[N <: Int : toI, B <: Int : toI]: Reals[4 * (B * N)] => Reals[B * (4 * N)] = x => x.divide[4 * B, N].transpose[4, B].flatten[N, Double].conversion

  override def mu[N <: Int : toI, M <: Int : toI]: Reals[Quadrupling[N] + Quadrupling[M]] => Reals[Quadrupling[N + M]] = x => {
    x.zip[N, M, 4]
  }

  override def mu_inv[N <: Int : toI, M <: Int : toI]: Reals[Quadrupling[N + M]] => Reals[Quadrupling[N] + Quadrupling[M]] = x => {
    x.unzip[N, M, 4]
  }

  override def eta: Reals[0] => Reals[Quadrupling[0]] = x => x.conversion

  override def eta_inv: Reals[Quadrupling[0]] => Reals[0] = x => x.conversion
}
