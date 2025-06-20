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







object IntEqualMacro{
  def singleton[A<:Int, B<:Int] = new =%=[A,B]{}
  def typesEqualImpl[A <: Int : Type, B <:Int : Type](using Quotes) : Expr[A =%= B] = {
    import quotes.reflect.*
    val tpeA = typeReduce(TypeRepr.of[A])
    val tpeB = typeReduce(TypeRepr.of[B])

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
}

