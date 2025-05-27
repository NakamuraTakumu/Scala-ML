package learner.utils

import scala.language.implicitConversions
import scala.reflect.ClassTag
import scala.util.{LowPriorityNotGiven, NotGiven}
import learner.utils.=%=

case class SizedArray[N <: Int : toI, T: ClassTag](params: T*) extends IndexedSeq[T] {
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
      output.updated(i + from, other(i))
    })
    output
  }

  def times[M <: Int](using toI[M], toI[M * N]): SizedArray[M * N, T] = {
    SizedArray.create[M * N, T](i => this (i % toI[N]))
  }

  def divide[Times <: Int : toI, M <: Int : toI](using N =%= Times * M): SizedArray[Times, SizedArray[M, T]] = {
    require(toI[Times] * toI[M] == toI[N])
    SizedArray.createSeq[Times, SizedArray[M, T]](i => this.slice[M](i * toI[M], (i + 1) * toI[M]))
  }


  def split[M <: Int : toI, L <: Int : toI](using M + L =%= N): (SizedArray[M, T], SizedArray[L, T]) = {
    require(toI[M] + toI[L] == toI[N])
    val (l1, l2) = array.splitAt(toI[M])
    (SizedArray(l1 *), SizedArray(l2 *))
  }

  def clone_r: SizedArray[N, T] = SizedArray[N, T](array.clone() *)

  def map[S: ClassTag](f: T => S): SizedArray[N, S] = SizedArray[N, S](super.map(f) *)

  def map2[S: ClassTag, T2](b: SizedArray[N, T2], f: T => T2 => S): SizedArray[N, S] = {
    SizedArray.create(i => {
      f(array(i))(b.array(i))
    })
  }

  def transpose[B <: Int : toI, M <: Int : toI](using N =%= B * M): SizedArray[M * B, T] = {
    SizedArray.create(i => {
      val m = i / toI[B]
      val b = i % toI[B]
      this (b * toI[M] + m)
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

  def flatMap[M <: Int : toI, S: ClassTag](f: T => SizedArray[M, S]): SizedArray[N * M, S] = SizedArray[N * M, S](super.flatMap(f) *)

  def flatten[M <: Int : toI, S: ClassTag](using T =:= SizedArray[M, S]): SizedArray[N * M, S] = SizedArray(super.flatten *)

  override def length: Int = array.length

  override def apply(i: Int): T = array.apply(i)

  def conversion[M <: Int : toI](using N =%= M): SizedArray[M, T] = this
}

object SizedArray {

  // indexを引数にとるλ式からRealsを作成
  def create[N <: Int : toI, T: ClassTag](f: Int => T): SizedArray[N, T] = {
    //apply[N](IntStream.range(0,toI[N]).boxed().parallel().map[Double](x => f(x)).toList*)
    SizedArray[N, T](Range(0, toI[N]).map(f).toArray *)
  }

  def createSeq[N <: Int : toI, T: ClassTag](f: Int => T): SizedArray[N, T] = {
    SizedArray[N, T](Range(0, toI[N]).map(f) *)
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

//type Dummy
//type Trans5[N <: Int, X1, X2, X3, X4, X5]
//type Trans4[N <: Int, X1, X2, X3, X4] = Trans5[N,X1,X2,X3,X4,Dummy]
//type Trans3[N <: Int, X1, X2, X3] = Trans4[N,X1, X2, X3, Dummy]
//type Trans2[N <: Int, X1, X2] = Trans3[N,X1,X2,Dummy]
//type Trans1[N <: Int, X1] = Trans2[N, X1, Dummy]
//type Trans[N <: Int] = Trans1[N,Dummy]
//type Trans[N <: Int]
//trait Trans[N <: Int]

//given refl[N <: Int, N2 <: Int,X1](using ev: => Trans1[N, X1] =:= Trans1[N2, X1]): (Trans1[N2,X1] =:= Trans1[N,X1]) = ev.flip
//
//given trans[N <: Int, N2 <: Int, N3 <: Int, X1, X2](using ev: => Trans2[N, X1,X2] =:= Trans2[N2, X1,X2], ev2: => Trans2[N2, X1,X2] =:= Trans2[N3, X1,X2]): (Trans2[N, X1,X2] =:= Trans2[N3, X1,X2]) = ev2.compose(ev)
//
//given prod[N <: Int, N2 <: Int, M <: Int, M2 <: Int, X1](using ev: Trans1[N,X1] =:= Trans1[N2,X1], ev2: Trans1[M,X1] =:= Trans1[M2,X1]): (Trans1[N * M,X1] =:= Trans1[N2 * M2,X1]) =
//  ev.asInstanceOf[Trans1[N * M,X1] =:= Trans1[N2 * M2,X1]]
//given plus[N <: Int, N2 <: Int,M <: Int, M2 <: Int, X1](using ev: Trans1[N,X1] =:= Trans1[N2,X1], ev2: Trans1[M,X1] =:= Trans1[M2,X1]): (Trans1[N+M,X1] =:= Trans1[N2+M2,X1]) =
//  ev.asInstanceOf[Trans1[N+M,X1] =:= Trans1[N2+M2,X1]]


//given plus[N <: Int, N2 <: Int, M <: Int, M2 <: Int](using ev: Trans[N] =:= Trans[N2], ev2: Trans[M] =:= Trans[M2]): (Trans[N + M] =:= Trans[N2 + M2]) =
//  ev.asInstanceOf[Trans[N + M] =:= Trans[N2 + M2]]
//
//given plus1[N <: Int, N2 <: Int](using ev: Trans[N] =:= Trans[N2]): (Trans[N + 0] =:= Trans[N2 + 0]) =
//  ev.asInstanceOf[Trans[N + 0] =:= Trans[N2 + 0]]
//
//given plus2[N <: Int, N2 <: Int](using ev: Trans[N] =:= Trans[N2]): (Trans[0 + N] =:= Trans[0 + N2]) =
//  ev.asInstanceOf[Trans[0 + N] =:= Trans[0 + N2]]
//
//given prod[N <: Int, N2 <: Int, M <: Int, M2 <: Int](using ev: Trans[N] =:= Trans[N2], ev2: Trans[M] =:= Trans[M2]): (Trans[N * M] =:= Trans[N2 * M2]) =
//  ev.asInstanceOf[Trans[N * M] =:= Trans[N2 * M2]]
//
//given prod1[N <: Int, N2 <: Int](using ev: Trans[N] =:= Trans[N2]): (Trans[N * 1] =:= Trans[N2 * 1]) =
//  ev.asInstanceOf[Trans[N * 1] =:= Trans[N2 * 1]]
//
//given prod2[N <: Int, N2 <: Int](using ev: Trans[N] =:= Trans[N2]): (Trans[1 * N] =:= Trans[1 * N2]) =
//  ev.asInstanceOf[Trans[1 * N] =:= Trans[1 * N2]]
//
//given prod3[N <: Int, N2 <: Int](using ev: Trans[N] =:= Trans[N2]): (Trans[N * 0] =:= Trans[N2 * 0]) =
//  ev.asInstanceOf[Trans[N * 0] =:= Trans[N2 * 0]]
//
//given prod4[N <: Int, N2 <: Int](using ev: Trans[N] =:= Trans[N2]): (Trans[0 * N] =:= Trans[0 * N2]) =
//  ev.asInstanceOf[Trans[0 * N] =:= Trans[0 * N2]]

//given plus[N <: Int, N2 <: Int,M <: Int, M2 <: Int](using ev: Trans[N] =:= Trans[N2], ev2: Trans[M] =:= Trans[M2], ev3: NotGiven[N =:= 0],ev4: NotGiven[N2 =:= 0],ev5: NotGiven[M =:= 0], ev6: NotGiven[M2 =:= 0]): (Trans[N+M] =:= Trans[N2+M2]) =
//  ev.asInstanceOf[Trans[N+M] =:= Trans[N2+M2]]
//given plus1[N <: Int, N2 <: Int,M <: Int](using ev: Trans[N] =:= Trans[N2],ev5: NotGiven[M =:= 0]): (Trans[N + M] =:= Trans[N2 + M]) =
//  ev.asInstanceOf[Trans[N+M] =:= Trans[N2+M]]
//
//given plus2[N <: Int, M <: Int, M2 <: Int](using ev: Trans[M] =:= Trans[M2], ev3: NotGiven[N =:= 0]): (Trans[N + M] =:= Trans[N + M2]) =
//  ev.asInstanceOf[Trans[N + M] =:= Trans[N + M2]]
//
//given prod1[N <: Int, N2 <: Int, M <: Int](using ev: Trans[N] =:= Trans[N2], ev5: NotGiven[M =:= 1]): (Trans[N * M] =:= Trans[N2 * M]) =
//  ev.asInstanceOf[Trans[N * M] =:= Trans[N2 * M]]
//
//given prod2[N <: Int, M <: Int, M2 <: Int](using ev: Trans[M] =:= Trans[M2], ev3: NotGiven[N =:= 1]): (Trans[N * M] =:= Trans[N * M2]) =
//  ev.asInstanceOf[Trans[N * M] =:= Trans[N * M2]]

//given prod[N <: Int, N2 <: Int, M <: Int, M2 <: Int](using ev: Trans[N] =:= Trans[N2], ev2: Trans[M] =:= Trans[M2]): (Trans[N * M] =:= Trans[N2 * M2]) =
//  ev.asInstanceOf[Trans[N * M] =:= Trans[N2 * M2]]

//given minus[N <: Int, N2 <: Int, M <: Int, M2 <: Int](using ev: Trans[N] =:= Trans[N2], ev2: Trans[M] =:= Trans[M2]): (Trans[N - M] =:= Trans[N2 - M2]) =
//  ev.asInstanceOf[Trans[N - M] =:= Trans[N2 - M2]]
//
//given div[N <: Int, N2 <: Int, M <: Int, M2 <: Int](using ev: Trans[N] =:= Trans[N2], ev2: Trans[M] =:= Trans[M2]): (Trans[N / M] =:= Trans[N2 / M2]) =
//  ev.asInstanceOf[Trans[N / M] =:= Trans[N2 / M2]]
//given zeroPlus[N <: Int, N2 <: Int](using ev: Trans[N] =:= Trans[N2]): (Trans[N] =:= Trans[N2 + 0]) =
//ev.asInstanceOf[Trans[N] =:= Trans[N2 + 0]]
//
//given plusZero[N <: Int, N2 <: Int](using ev: Trans[N] =:= Trans[N2]): (Trans[N] =:= Trans[0 + N2]) =
//  ev.asInstanceOf[Trans[N] =:= Trans[0 + N2]]
//
//given zeroZero: (Trans[0 + 0] =:= Trans[0]) =
//  summon[Trans[0] =:= Trans[0]].asInstanceOf[Trans[0 + 0] =:= Trans[0]]
//
//given assocPlus[N <: Int, M <: Int, R <: Int, N2 <: Int, M2 <: Int, R2 <: Int]
//(using Trans[N] =:= Trans[N2], Trans[M] =:= Trans[M2], Trans[R] =:= Trans[R2]): (Trans[(N + M) + R] =:= Trans[N2 + (M2 + R2)]) =
//  summon[Trans[(N + M) + R] =:= Trans[(N + M) + R]].asInstanceOf[Trans[(N + M) + R] =:= Trans[N2 + (M2 + R2)]]
//
//given oneProd[N <: Int, N2 <: Int](using Trans[N] =:= Trans[N2]): (Trans[N] =:= Trans[N2 * 1]) =
//  summon[Trans[N] =:= Trans[N]].asInstanceOf[Trans[N] =:= Trans[N2 * 1]]
//
//given prodOne[N <: Int, N2 <: Int](using ev: Trans[N] =:= Trans[N2]): (Trans[N] =:= Trans[1 * N2]) =
//  ev.asInstanceOf[Trans[N] =:= Trans[1 * N2]]
//
//given oneOne: (Trans[1 * 1] =:= Trans[1]) =
//  summon[Trans[1] =:= Trans[1]].asInstanceOf[Trans[1 * 1] =:= Trans[1]]
//
//given plusMinus[N <: Int, N2 <: Int](using ev: Trans[N] =:= Trans[N2]): (Trans[N - N2] =:= Trans[0]) =
//  ev.asInstanceOf[Trans[N - N2] =:= Trans[0]]
//
//given minusPlus[N <: Int, N2 <: Int, M <: Int, M2 <: Int](using ev: Trans[N] =:= Trans[N2], ev2: Trans[M] =:= Trans[M2]): (Trans[(M - N2) + N] =:= Trans[M2]) =
//  ev.asInstanceOf[Trans[(M - N2) + N] =:= Trans[M2]]
//
//given prodPlus[N <: Int, N2 <: Int, N3 <: Int, M <: Int, M2 <: Int](using ev: Trans[N] =:= Trans[N2], ev3: Trans[N] =:= Trans[N3], ev2: Trans[M] =:= Trans[M2]): (Trans[(M * N) + N2] =:= Trans[(M2 + 1) * N3]) =
//  ev.asInstanceOf[Trans[(M * N) + N2] =:= Trans[(M2 + 1) * N3]]
//
//given plusProd[N <: Int, N2 <: Int, N3 <: Int, M <: Int, M2 <: Int](using ev: Trans[N] =:= Trans[N2], ev3: Trans[N] =:= Trans[N3], ev2: Trans[M] =:= Trans[M2]): (Trans[N2 + (M * N)] =:= Trans[(1 + M2) * N3]) =
//  ev.asInstanceOf[Trans[N2 + (M * N)] =:= Trans[(1 + M2) * N3]]
//
//given prodZero[N <: Int]: (Trans[N * 0] =:= Trans[0]) =
//  summon[0 =:= 0].asInstanceOf[Trans[N * 0] =:= Trans[0]]
//
//given zeroProd[N <: Int]: (Trans[0 * N] =:= Trans[0]) =
//  summon[0 =:= 0].asInstanceOf[Trans[0 * N] =:= Trans[0]]