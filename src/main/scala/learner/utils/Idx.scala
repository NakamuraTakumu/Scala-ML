package learner.utils


case class Idx[N <: Int : toI](int : Int){
  def +[M <: Int : toI](other : Idx[M]): Idx[N+M] = Idx(this.int + other.int)
  def *[M <: Int : toI](other : Idx[M]): Idx[N*M] = Idx(this.int * other.int)
}


given IdxConv[A <: Int : toI, B <: Int : toI](using A =%= B)
: Conversion[Idx[A], Idx[B]] with {
  override def apply(x: Idx[A]): Idx[B] = x.asInstanceOf
}
object Idx{

  inline def Int2Idx[N <: Int : toI](i : Int) : Idx[N] = ${Int2IdxImpl[N]('i)}

  def foreach[N <: Int : toI](f : Idx[N] => Unit) ={
      Range(0, toI[N]).foreach(x => f(Idx(x)))
  }

  def cord2Idx[H <: Int : toI, W <: Int : toI](h: Idx[H], w: Idx[W]): Idx[H * W] = {
    Idx(w.int + (h.int * toI[W]))
  }

  def idx2Cord[H <: Int : toI, W <: Int : toI](i: Idx[H * W]): (Idx[H], Idx[W]) = {
    (Idx(i.int / toI[W]), Idx(i.int % toI[W]))
  }
}
