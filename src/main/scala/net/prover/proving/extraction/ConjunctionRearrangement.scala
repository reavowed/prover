package net.prover.proving.extraction

import net.prover.model.*
import net.prover.model.proof.{Step, StepContext, StepLike}
import net.prover.parsing.KnownWordParser

/**
  * A type statement rearranged so that it matches the premise of a deconstruction, e.g.
  * `(∘ is a binary operation ∧ ∘ is on A) ∧ ∘ is commutative` from "∘ is an associative commutative binary operation on
  * A". Only the steps that combine conjuncts are included, as the conjuncts themselves are simplifications of the
  * statement being rearranged.
  */
case class ConjunctionRearrangement(steps: Seq[Step.AssertionStep]) extends StepLike.Wrapper with StepLike.SingleStep {
  override def substeps: Seq[Step.AssertionStep] = steps
  override def toProofStep: Step.ElidedStep = Step.ElidedStep(steps, None, Some(ConjunctionRearrangement.description))
  override def length: Int = toProofStep.length
  def inferences: Seq[Inference] = steps.map(_.inference)
  override def serializedLines: Seq[String] = {
    steps.flatMap(_.serializedLines).indentInLabelledBracesIfPresent(ConjunctionRearrangement.label)
  }
}

object ConjunctionRearrangement {
  val label = "rearrangement"
  val description = "Rearrangement"

  def ifNecessary(steps: Seq[Step.AssertionStep]): Option[ConjunctionRearrangement] = {
    if (steps.nonEmpty) Some(ConjunctionRearrangement(steps)) else None
  }

  def parser(implicit stepContext: StepContext, provingContext: ProvingContext): KnownWordParser[ConjunctionRearrangement] = {
    KnownWordParser(label) {
      Step.listParser(stepContext => Step.AssertionStep.parser(stepContext, implicitly))(stepContext.forChild())
        .map(result => ConjunctionRearrangement(result._1))
        .inBraces
    }
  }
}
