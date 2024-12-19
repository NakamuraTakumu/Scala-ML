package learner.utils

trait Forall[P[_]] {
  def apply[A]: P[A]
}

trait ForallInt[P[_ <: Int]] {
  def apply[A <: Int : toI]: P[A]
}

type Nat[F[_], G[_]] = Forall[({type H[A] = F[A] => G[A]})#H]
