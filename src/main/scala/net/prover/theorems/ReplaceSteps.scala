package net.prover.theorems

import net.prover.entries.{StepWithContext, StepsWithContext, TheoremWithContext}
import net.prover.model.*
import net.prover.model.entries.Theorem
import net.prover.model.entries.Theorem.Proof
import net.prover.model.proof.Step
import scalaz.Traverse
import scalaz.std.option.*
import scalaz.syntax.traverse.*

object ReplaceSteps {
  def apply[F[_] : Traverse](theoremWithContext: TheoremWithContext, proofIndex: Int, stepIndexes: Seq[Int])(f: StepsWithContext => Option[F[Seq[Step]]]): Option[F[Theorem]] = {
    theoremWithContext.theorem.proofs.splitAtIndexIfValid(proofIndex).flatMap { case (before, proof, after) =>
      apply(theoremWithContext.atProof(proof).stepsWithContext, stepIndexes)(f)
        .map(_.map(newSteps => theoremWithContext.theorem.copy(proofs = (before :+ Proof(newSteps)) ++ after)))
    }
  }
  def apply[F[_] : Traverse](stepsWithContext: StepsWithContext, stepIndexes: Seq[Int])(f: StepsWithContext => Option[F[Seq[Step]]]): Option[F[Seq[Step]]] = {
    stepIndexes match {
      case Nil =>
        f(stepsWithContext)
      case head +: tail =>
        stepsWithContext.steps.splitAtIndexIfValid(head).flatMap { case (before, step, after) =>
          apply(stepsWithContext.atChild(before, step), tail)(f).map(_.map(newStep => (before :+ newStep) ++ after))
        }
    }
  }
  def apply[F[_] : Traverse](stepWithContext: StepWithContext, stepIndexes: Seq[Int])(f: StepsWithContext => Option[F[Seq[Step]]]): Option[F[Step]] = {
    for {
      childrenWithContext <- StepChildren(stepWithContext)
      newChildren <- apply(childrenWithContext, stepIndexes)(f)
      newStep <- newChildren.traverse(StepChildren.replace(stepWithContext.step, _)(stepWithContext.stepProvingContext))
    } yield newStep
  }
}
