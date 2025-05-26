package learner.utils

import learner.lens.{Lens, ParaLens}
import =%=.singleton
import scala.annotation.targetName
import scala.quoted.*
import scala.collection.immutable.Map.Map2
import scala.compiletime.ops.int.S
import scala.reflect.ClassTag
import scala.util.NotGiven
import scala.compiletime.ops.int

given sizedArrayConv[N <: Int : toI, M <: Int : toI, T: ClassTag](using N =%= M): Conversion[SizedArray[N, T], SizedArray[M, T]] with
  def apply(l: SizedArray[N, T]): SizedArray[M, T] = l.asInstanceOf[SizedArray[M, T]]

given paraLensConv[P <: Int : toI, A <: Int : toI, B <: Int : toI, P2 <: Int : toI, A2 <: Int : toI, B2 <: Int : toI](using P =%= P2, A =%= A2, B =%= B2)
: Conversion[ParaLens[P, A, B], ParaLens[P2, A2, B2]] with
  def apply(l: ParaLens[P, A, B]): ParaLens[P2, A2, B2] = l.asInstanceOf[ParaLens[P2, A2, B2]]

given lensConv[A <: Int : toI, B <: Int : toI, A2 <: Int : toI, B2 <: Int : toI](using A =%= A2, B =%= B2)
: Conversion[Lens[A, B], Lens[A2, B2]] with
  def apply(l: Lens[A, B]): Lens[A2, B2] = l.asInstanceOf[Lens[A2, B2]]

trait =%=[A <: Int, B <: Int] {
}

object =%={
  def singleton[A<:Int, B<:Int] = new =%=[A,B]{}
}
transparent inline given typesEqual[A<: Int, B<:Int]: (A =%= B)  =
  ${ typesEqualImpl[A,B]}

def typesEqualImpl[A <: Int : Type, B <:Int : Type](using Quotes) : Expr[A =%= B] = {
  import quotes.reflect.*
  val tpeA = typeReduce(TypeRepr.of[A])
  val tpeB = typeReduce(TypeRepr.of[B])

  // try{
  //   println("------------------------")
  //   println(showType(TypeRepr.of[A]) + " : " + showType(tpeA))
  //   println(showType(TypeRepr.of[B]) + " : " + showType(tpeB))
  //   println("------------------------")
  // } catch {
  //   case e : Exception => print("failed to print types")
  // }

  if (tpeA =:= tpeB){
    '{singleton[A,B]}
  }else {
    report.errorAndAbort("not equal")
  }
}

def reducePlus(using Quotes)(t : quotes.reflect.TypeRepr): quotes.reflect.TypeRepr = {
  import quotes.reflect.*
  val left = t.typeArgs(0)
  val right = t.typeArgs(1)

  val r_left = typeReduce(left)
  val r_right = typeReduce(right)

  val zero = TypeRepr.of[0]
  val one = TypeRepr.of[1]
  if (r_left =:= zero){
    return r_right
  }
  if (r_right =:= zero){
    return r_left
  }

  if (isTermPlus(r_right)){
    val r_left2 = typeReduce(r_right.typeArgs(0))
    val r_right2 = typeReduce(r_right.typeArgs(1))
    return plusApply(typeReduce(plusApply(r_left,r_left2)),r_right2)
  }
  return plusApply(r_left, r_right)
}

def reduceTimes(using Quotes)(t : quotes.reflect.TypeRepr): quotes.reflect.TypeRepr = {
  import quotes.reflect.*
  val left = t.typeArgs(0)
  val right = t.typeArgs(1)

  val r_left = typeReduce(left)
  val r_right = typeReduce(right)

  val zero = TypeRepr.of[0]
  val one = TypeRepr.of[1]
  if (r_left =:= one){
    return r_right
  }
  if (r_right =:= one){
    return r_left
  }

  if (r_left =:= zero){
    return zero
  }
  if (r_right =:= zero){
    return zero
  }
  if (isTermPlus(r_left)){
    val r_left2 = typeReduce(r_left.typeArgs(0))
    val r_right2 = typeReduce(r_left.typeArgs(1))
    return plusApply(typeReduce(timesApply(r_left2, r_right)), typeReduce(timesApply(r_right2, r_right)))
  }
  if (isTermTimes(r_right)){
    val r_left2 = typeReduce(r_right.typeArgs(0))
    val r_right2 = typeReduce(r_right.typeArgs(1))
    return timesApply(typeReduce(timesApply(r_left,r_left2)),r_right2)
  }
  return timesApply(r_left, r_right)
}

def typeReduce(using Quotes)(t : quotes.reflect.TypeRepr): quotes.reflect.TypeRepr = {
  import quotes.reflect.*
  if (isTermPlus(t)) 
    return reducePlus(t)
  if (isTermTimes(t))
    return reduceTimes(t)
  return t
}

def isTermPlus(using Quotes)(t : quotes.reflect.TypeRepr): Boolean ={
  import quotes.reflect.*
  t.typeSymbol == TypeRepr.of[+].typeSymbol
}

def isTermTimes(using Quotes)(t : quotes.reflect.TypeRepr): Boolean ={
  import quotes.reflect.*
  t.typeSymbol == TypeRepr.of[*].typeSymbol
}

def isTermSucc(using Quotes)(t : quotes.reflect.TypeRepr): Boolean ={
  import quotes.reflect.*
  t.typeSymbol == TypeRepr.of[int.S].typeSymbol
}

def plusApply(using Quotes)(t1 : quotes.reflect.TypeRepr, t2 : quotes.reflect.TypeRepr) = {
  import quotes.reflect.*
  TypeRepr.of[+].appliedTo(List(t1, t2))
}

def timesApply(using Quotes)(t1 : quotes.reflect.TypeRepr, t2 : quotes.reflect.TypeRepr) = {
  import quotes.reflect.*
  TypeRepr.of[*].appliedTo(List(t1, t2))
}

def succApply(using Quotes)(t1 : quotes.reflect.TypeRepr) = {
  import quotes.reflect.*
  TypeRepr.of[int.S].appliedTo(List(t1))
}

def showType(using Quotes)(t : quotes.reflect.TypeRepr): String = {
  if (isTermPlus(t)){
    val left = t.typeArgs(0)
    val right = t.typeArgs(1)
    return "(" + showType(left) + " ++ " + showType(right) + ")"
  }else if (isTermTimes(t)){
    val left = t.typeArgs(0)
    val right = t.typeArgs(1)
    return "(" + showType(left) + " ** " + showType(right) + ")"
  } else {
    try {
      return t.show
    } catch{
      case e : Exception => return t.typeSymbol.name
    }
  }
}

// object =%= {
//   def test[N <: Int, M <: Int, B <: Int, I <: Int](): Unit = {
//     //    summon[N =%= N * 1]
//     //
//     //    summon[NotGiven[N * M =%= M * N]]
//     //    summon[NotGiven[N + M =%= M + N]]
//     //    summon[NotGiven[B * (N + M) =%= (B * N) + (B * M)]]
//     //    summon[NotGiven[5 + 5 =%= 10]]
//     //    summon[NotGiven[2 * 5 =%= 10]]
//     //
//     //
//     //    summon[M + (0 + N) =%= M + (N + 0)]
//     //    summon[(1 * (N * 1)) =%= N]
//     //    summon[(1 * (N * 1)) =>= N]
//     //
//     //    summon[N + 0 =%= N]
//     //    summon[0 + 0 =%= 0]
//     //    summon[0 + N =%= 0 + N + 0]
//     //    summon[0 * N =%= 0]
//     //    summon[0 =%= 0 * N]
//     //    summon[(N + M) + B =%= N + (M + B)]
//     //    summon[N + (M + B) =%= (N + M) + B]
//     //    summon[(N * M) * B =%= N * (M * B)]
//     //    summon[N * (M * B) =%= (N * M) * B]
//     //    summon[0 * 0 =%= 0]
//     //
//     //    summon[N * 1 =%= N]
//     //
//     //    summon[B + (M * N) + N =%= B + ((M + 1) * N)]
//     //    summon[B + ((M + 1) * N) =%= B + (M * N) + N]
//     //
//     //    summon[B + (S[I] * N) =%= B + ((I * N) + N)]
//     //
//     //    summon[(1 + (N * 1)) + 0 =%= 1 + N]
//     //    summon[(N + (M * N)) =%= ((1 + M) * N)]
//     //    summon[(1 + (M * 1)) =%= ((1 + M) * 1)]
//     //
//     //    summon[M =%= M + (0 * N)]

//     summon[isNormal[N]]
//     summon[isNormal[0]]
//     summon[NotGiven[isNormal[N + 0]]]
//     summon[NotGiven[isNormal[N + (M + B)]]]
//   }
//   def singleton_p[A <: Int, B <: Int]: (A =%= B) = new=%=[A, B] {}

//   //  def Norm[N <:Int : toI](using ev : Normalize[N]): ev.Result = 0.asInstanceOf
//   //  def test[N <:Int : toI, M<:Int : toI, L<:Int : toI](): Unit = {
//   ////    val t : N = Norm[0+0+N]
//   ////    val t2: 0 + N = Norm[0 + 0 + N]
//   ////    val t3 : N = Norm[0+N]
//   //    given (N =>= M) with {}
//   //    given (M =>= L) with {}
//   //  }

//   given derive[N <: Int, M <: Int, L <: Int](using N =>= L, M =>= L): (N =%= M) = singleton_p
// }

// trait isNormal[N <: Int]

// trait NotRefl[N <: Int, L <: Int]

// trait Normalize[N <: Int : toI] {
//   type Result <: Int

//   given toI[Result] with {
//     override def v: Int = toI[N]
//   }
// }

// given [N <: Int : toI, L <: Int](using N =>= L, isNormal[L]): Normalize[N] with {
//   override type Result = L
// }

// given [N <: Int, L <: Int](using N =>= L, NotGiven[N =:= L]): NotRefl[N, L] with {}

// given [N <: Int, L <: Int](using NotGiven[NotRefl[N, L]]): isNormal[N] with {}

// trait =>=[A <: Int, B <: Int] {
// }

// trait =>>=[A <: Int, B <: Int] extends =>=[A, B] {
// }

// trait =>>>=[A <: Int, B <: Int] extends =>>=[A, B] {
// }

// trait =>>>>=[A <: Int, B <: Int] extends =>>>=[A, B] {
// }


// object =>= {
//   given ref[N <: Int]: (N =>= N) = singleton

//   given trans[N <: Int, M <: Int, L <: Int](using N =>= M, M =>= L): (N =>= L) = singleton
// }

// object =>>= {
//   given plus[N <: Int, N2 <: Int, M <: Int, M2 <: Int](using N =>= N2, M =>= M2)
//   : ((N + M) =>>= (N2 + M2)) = singleton

//   given prod[N <: Int, N2 <: Int, M <: Int, M2 <: Int](using N =>= N2, M =>= M2)
//   : ((N * M) =>>= (N2 * M2)) = singleton

//   given assocProd[N <: Int, M <: Int, L <: Int]: (N * (M * L) =>>= (N * M * L)) = singleton

//   given assocPlus[N <: Int, M <: Int, L <: Int]: (N + (M + L) =>>= (N + M + L)) = singleton
// }


// object =>>>= {
//   def singleton[A <: Int, B <: Int]: (A =>>>= B) = new=>>>=[A, B] {}

//   given plusOne[N <: Int]: ((N + 1) =>>>= S[N]) = singleton

//   given onePlus[N <: Int]: ((1 + N) =>>>= S[N]) = singleton

//   given oneOne: ((1 + 1) =>>>= 2) = singleton

//   given plusZero[N <: Int]: ((N + 0) =>>>= N) = singleton

//   given zeroPlus[N <: Int]: ((0 + N) =>>>= N) = singleton

//   given zeroZeroPlus[N <: Int]: ((0 + 0) =>>>= 0) = singleton

//   given oneOneProd: ((1 * 1) =>>>= 1) = singleton

//   given prodOne[N <: Int]: ((N * 1) =>>>= N) = singleton

//   given oneProd[N <: Int]: ((1 * N) =>>>= N) = singleton

//   given oneZero: ((1 * 0) =>>>= 0) = singleton

//   given zeroOne: ((0 * 1) =>>>= 0) = singleton

//   given prodZero[N <: Int]: ((N * 0) =>>>= 0) = singleton

//   given zeroProd[N <: Int]: ((0 * N) =>>>= 0) = singleton

//   given zeroZeroProd[N <: Int]: ((0 * 0) =>>>= 0) = singleton

//   given prodPlus[N <: Int, M <: Int, L <: Int]: ((N + M) * L =>>>= (N * L) + (M * L)) = singleton

//   given prodPlusZero[N <: Int, M <: Int]: ((N + M) * 0 =>>>= 0) = singleton

//   given prodPlusOne[N <: Int, M <: Int]: ((N + M) * 1 =>>>= N + M) = singleton
// }

