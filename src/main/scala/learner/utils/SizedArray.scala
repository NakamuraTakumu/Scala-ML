package learner.utils

import scala.language.implicitConversions
import scala.reflect.ClassTag
import scala.util.{LowPriorityNotGiven, NotGiven}
import learner.utils.=%=

case class SizedArray[N <: Int : toI, T: ClassTag](params: T*) extends Iterable[T]{

  override def iterator: Iterator[T] = array.iterator

  require(toI[N] == params.length)
  val array = params.toArray

  def ++[M <: Int : toI](r: SizedArray[M, T]): SizedArray[N + M, T] = {
    SizedArray[N + M, T](this.array ++ r.array *)
  }

  def swap[M <: Int : toI, L <: Int : toI](using M + L =%= N) : SizedArray[L + M, T] = {
    val (m,l) = this.split[M,L]
    l ++ m
  }

  def take[M <: Int : toI]: SizedArray[M, T] = {
    SizedArray[M, T](array.take(toI[M]) *)
  }

  def takeRight[M <: Int : toI]: SizedArray[M, T] = {
    require(toI[N] >= toI[M])
    SizedArray[M, T](array.takeRight(toI[M]) *)
  }

  def slice[M <: Int](from: Int, until: Int)(using toI[M]): SizedArray[M, T] = {
    require(until - from == toI[M])
    require(toI[M] <= toI[N])
    SizedArray[M, T](array.slice(from, until) *)
  }

  def patch[M <: Int](from: Int, other: SizedArray[M, T])(using toI[M]): SizedArray[N, T] = {
    val output = this.clone_r
    Range(0, toI[M]).foreach(i => {
      output.array.updated(i + from, other(Idx(i)))
    })
    output
  }

  def times[M <: Int](using toI[M], toI[M * N]): SizedArray[M * N, T] = {
    SizedArray.create[M * N, T](i => this (Idx[N](i.int % toI[N])))
  }

  def divide[Times <: Int : toI, M <: Int : toI](using N =%= Times * M): SizedArray[Times, SizedArray[M, T]] = {
    require(toI[Times] * toI[M] == toI[N])
    SizedArray.createSeq[Times, SizedArray[M, T]](i => this.slice[M](i.int * toI[M], (i.int + 1) * toI[M]))
  }


  def split[M <: Int : toI, L <: Int : toI](using M + L =%= N): (SizedArray[M, T], SizedArray[L, T]) = {
    require(toI[M] + toI[L] == toI[N])
    val (l1, l2) = array.splitAt(toI[M])
    (SizedArray(l1 *), SizedArray(l2 *))
  }

  def clone_r: SizedArray[N, T] = SizedArray[N, T](array.clone() *)

  def map[S: ClassTag](f: T => S): SizedArray[N, S] = SizedArray[N, S](array.map(f) *)

  def map2[S: ClassTag, T2](b: SizedArray[N, T2], f: T => T2 => S): SizedArray[N, S] = {
    SizedArray.create(i => {
      f(array(i.int))(b.array(i.int))
    })
  }

  def transpose[B <: Int : toI, M <: Int : toI](using N =%= B * M): SizedArray[M * B, T] = {
    SizedArray.create(i => {
      val (m, b) = Idx.idx2Cord(i)
      val t : Idx[B*M] = Idx.cord2Idx(b,m)
      this(t)
    })
  }

  def zip[M <: Int : toI, L <: Int : toI, B <: Int : toI](using (B * M) + (B * L) =%= N): SizedArray[B * (M + L), T] = {
    val (a1, a2) = this.split[B * M, B * L]
    val t1 = a1.divide[B, M]
    val t2 = a2.divide[B, L]
    val t3 = SizedArray.create[B, SizedArray[M + L, T]](i => t1(i) ++ t2(i))
    t3.flatten[M + L, T]
  }

  def unzip[M <: Int : toI, L <: Int : toI, B <: Int : toI](using N =%= B * (M + L)): SizedArray[(B * M) + (B * L), T] = {
    val t = this.divide[B, M + L]
    val t1 = t.map(x => x.split[M, L]._1)
    val t2 = t.map(x => x.split[M, L]._2)
    t1.flatten[M, T] ++ t2.flatten[L, T]
  }

  def flatMap[M <: Int : toI, S: ClassTag](f: T => SizedArray[M, S]): SizedArray[N * M, S] = SizedArray[N * M, S](array.flatMap(f) *)

  def flatten[M <: Int : toI, S: ClassTag](using T =:= SizedArray[M, S]): SizedArray[N * M, S] = SizedArray(array.flatten[S] *)
  // def flatten[M <: Int : toI, S: ClassTag, M2 <: Int : toI, S2: ClassTag](using T =:= SizedArray[M2, S2], isSizedArrayEq[M, M2, S, S2]): SizedArray[N * M, S] = 
  //   SizedArray(array.flatten[S2].asInstanceOf *)

  def length: Int = array.length

  def apply(i: Idx[N]): T = array.apply(i.int)
  inline def apply(i: Int): T = apply(Idx.Int2Idx[N](i))

  def conversion[M <: Int : toI](using N =%= M): SizedArray[M, T] = this
}

trait isSizedArrayEq[N <: Int, M<:Int, T, S]
given[N<:Int : toI, M<: Int: toI, T](using N =%= M) : isSizedArrayEq[N,M,T,T] with {}
given[N<:Int : toI, M<: Int: toI, N2<:Int : toI, M2<: Int: toI, T](using N =%= M, isSizedArrayEq[N2, M2, T, T]) : isSizedArrayEq[N,M,SizedArray[N2,T],SizedArray[M2, T]] with {}

given sizedArrayConv[N <: Int : toI, M <: Int : toI, T: ClassTag, S: ClassTag](using isSizedArrayEq[N,M,T,S]): Conversion[SizedArray[N, T], SizedArray[M, S]] with
  def apply(l: SizedArray[N, T]): SizedArray[M, S] = l.asInstanceOf

object SizedArray {

  // indexを引数にとるλ式からRealsを作成
  def create[N <: Int : toI, T: ClassTag](f: Idx[N] => T): SizedArray[N, T] = {
    SizedArray[N, T](Range(0, toI[N]).map(x => f(Idx(x))).toArray *)
  }

  def createSeq[N <: Int : toI, T: ClassTag](f: Idx[N] => T): SizedArray[N, T] = {
    SizedArray[N, T](Range(0, toI[N]).map(x => f(Idx{x})) *)
  }

  def prodWith[N <: Int : toI, M <: Int : toI, X <: Int : toI, Y <: Int : toI, T: ClassTag, S: ClassTag](f: SizedArray[N, T] => SizedArray[M, S], g: SizedArray[X, T] => SizedArray[Y, S]): SizedArray[N + X, T] => SizedArray[M + Y, S] = {
    val output: SizedArray[N + X, T] => SizedArray[M + Y, S] = nx => {
      var r1: SizedArray[M, S] = null
      var r2: SizedArray[Y, S] = null
      Range(0, 2).foreach(c => {
        if (c == 0) {
          r1 = f(nx.take[N])
        } else {
          r2 = g(nx.takeRight[X])
        }
      })
      r1 ++ r2
    }
    output
  }

  def empty[T: ClassTag]: SizedArray[0, T] = SizedArray[0, T]()
}
