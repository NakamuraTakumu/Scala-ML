// package learner.utils

// import learner.LearnerBuilder
// import learner.lens.rd.RdCopy

// case class Ignoring[A <:Int : toI, P<:Int : toI, Q<:Int: toI, S[_ <: Int] <: Int](learnerBuilder: LearnerBuilder[S]){
//   def runner : Reals[Q+P+A] => (Reals[P+A], Reals[P+A] => (Reals[Q+A], Reals[Q+A] => Reals[Q+P+A]))  = (qpa : Reals[Q+P+A]) =>{
//     val (qp, input) = qpa.split[Q + P,A]
//     val (param2, param1) = qp.split[Q,P]
//     (param1 ++ input, (modifiedParam1Input : Reals[P+A]) => {
//       val (modifiedParam1, modifiedInput) = modifiedParam1Input.split[P,A]
//       (param2 ++ modifiedInput, (modifiedParam2Input2 : Reals[Q+A]) =>{
//         val (modifiedParam2, _) = modifiedParam2Input2.split[Q,A]
//         (modifiedParam2 ++ modifiedParam1 ++ modifiedInput)
//       })
//     })
//   }

//   def runner_backward : Reals[Q+P+A] => (Reals[P+A], Reals[P+A] => (Reals[Q+A], Reals[Q+A] => Reals[Q+P+A])) = {
//     val copy: learnerBuilder.Learner[0, A, A + A] = learnerBuilder.Learner(RdCopy[A, 2]).asInstanceOf
//     (qpa : Reals[Q+P+A]) =>{
//       val (qp, input) = qpa.split[Q + P, A]
//       val (param2, param1) = qp.split[Q, P]
//       (param1 ++ input, (modifiedParam1Input: Reals[P + A]) => {
//         val (modifiedParam1, modifiedInput) = modifiedParam1Input.split[P, A]
//         (param2 ++ modifiedInput, (modifiedParam2Input2: Reals[Q + A]) => {
//           val (modifiedParam2, modifiedInput2) = modifiedParam2Input2.split[Q, A]
//           (modifiedParam2 ++ modifiedParam1 ++ copy.p(input, modifiedInput ++ modifiedInput2))
//         })
//       })
//     }
//   }

//   def runner_default : Reals[Q+P+A] => (Reals[P+A], Reals[P+A] => (Reals[Q+A], Reals[Q+A] => Reals[Q+P+A])) = {
//     val copy: learnerBuilder.Learner[0, A, A + A] = learnerBuilder.Learner(RdCopy[A, 2]).asInstanceOf
//     (qpa : Reals[Q+P+A]) =>{
//       val (qp, input) = qpa.split[Q + P, A]
//       val (param2, param1) = qp.split[Q, P]
//       (param1 ++ input, (modifiedParam1Input: Reals[P + A]) => {
//         val (modifiedParam1, modifiedInput) = modifiedParam1Input.split[P, A]
//         (param2 ++ input, (modifiedParam2Input2: Reals[Q + A]) => {
//           val (modifiedParam2, modifiedInput2) = modifiedParam2Input2.split[Q, A]
//           (modifiedParam2 ++ modifiedParam1 ++ copy.p(input, modifiedInput ++ modifiedInput2))
//         })
//       })
//     }
//   }
// }
