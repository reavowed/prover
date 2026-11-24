package net.prover.proving.extraction

import net.prover.model.{Inference, ProvingContext}
import net.prover.model.expressions.Statement
import net.prover.model.proof.{Step, StepLike}
import net.prover.proving.extraction.PartiallyAppliedExtraction.{ChainedRewriteStep, ExtractionStep}

case class PartiallyAppliedExtraction(
  mainPremise: Statement,
  extractionPremises: Seq[Statement],
  conclusion: Statement,
  extractionSteps: Seq[ExtractionStep],
  reversalStep: Option[Step.AssertionStep],
  leftRewrite: Option[ChainedRewriteStep],
  rightRewrite: Option[ChainedRewriteStep],
  variableTracker: VariableTracker)
{
  /** The inferences of the extraction steps. Rearrangements aren't included, as they're determined by the steps after them. */
  private def extractionStepInferences: Seq[Inference.Summary] = extractionSteps.collect { case step: Step.AssertionStep => step.inference }
  def getDefinition: ExtractionDefinition = {
    ExtractionDefinition(
      extractionStepInferences,
      reversalStep.map(_.inference))
  }
  private def prependStepPremises(step: Step.AssertionStep): PartiallyAppliedExtraction = {
    copy(
      mainPremise = step.premises.head.statement,
      extractionPremises = step.premises.tail.map(_.statement) ++ extractionPremises)
  }
  private def appendStepPremisesAndConclusion(step: Step.AssertionStep): PartiallyAppliedExtraction = {
    copy(
      extractionPremises = extractionPremises ++ step.premises.tail.map(_.statement),
      conclusion = step.statement)
  }
  def prependExtractionStep(newExtractionStep: Step.AssertionStep): PartiallyAppliedExtraction = {
    prependStepPremises(newExtractionStep)
      .copy(extractionSteps = newExtractionStep +: extractionSteps)
  }
  def appendExtractionStep(
    newExtractionStep: Step.AssertionStep,
    newVariableTracker: Option[VariableTracker] = None
  ): PartiallyAppliedExtraction = {
    appendStepPremisesAndConclusion(newExtractionStep)
      .copy(
        extractionSteps = extractionSteps :+ newExtractionStep,
        variableTracker = newVariableTracker.getOrElse(variableTracker))
  }
  /**
    * Adds a rearrangement of the source statement, where the next step applies to part of the source rather than the
    * whole of it (in which case there may be no steps). The rearrangement may also combine the source with other
    * statements, which become premises of the extraction - e.g. "∘ is a binary operation on A", to apply
    * "Definition of Commutative on A" to "∘ is commutative".
    */
  def prependRearrangement(steps: Seq[Step.AssertionStep], sourceStatement: Statement, additionalPremises: Seq[Statement] = Nil): PartiallyAppliedExtraction = {
    copy(
      mainPremise = sourceStatement,
      extractionPremises = additionalPremises ++ extractionPremises,
      extractionSteps = ConjunctionRearrangement.ifNecessary(steps).toSeq ++ extractionSteps)
  }
  def appendRearrangement(
    steps: Seq[Step.AssertionStep],
    targetStatement: Statement,
    additionalPremises: Seq[Statement] = Nil,
    newVariableTracker: Option[VariableTracker] = None
  ): PartiallyAppliedExtraction = {
    copy(
      extractionPremises = extractionPremises ++ additionalPremises,
      conclusion = targetStatement,
      extractionSteps = extractionSteps ++ ConjunctionRearrangement.ifNecessary(steps).toSeq,
      variableTracker = newVariableTracker.getOrElse(variableTracker))
  }
  def prependReversal(newReversalStep: Step.AssertionStep): PartiallyAppliedExtraction = {
    prependStepPremises(newReversalStep)
      .copy(reversalStep = Some(newReversalStep))
  }
  def appendReversal(newReversalStep: Step.AssertionStep): PartiallyAppliedExtraction = {
    appendStepPremisesAndConclusion(newReversalStep)
      .copy(reversalStep = Some(newReversalStep))
  }
  def prependLeftRewrite(rewriteStep: Step.AssertionStep, chainingStep: Step.AssertionStep): PartiallyAppliedExtraction = {
    copy(
      mainPremise = chainingStep.premises.last.statement,
      extractionPremises = extractionPremises ++ rewriteStep.premises.map(_.statement),
      leftRewrite = Some(ChainedRewriteStep(rewriteStep, chainingStep)))
  }
  def appendLeftRewrite(rewriteStep: Step.AssertionStep, chainingStep: Step.AssertionStep): PartiallyAppliedExtraction = {
    copy(
      extractionPremises = extractionPremises ++ rewriteStep.premises.map(_.statement),
      conclusion = chainingStep.statement,
      leftRewrite = Some(ChainedRewriteStep(rewriteStep, chainingStep)))
  }
  def prependRightRewrite(rewriteStep: Step.AssertionStep, chainingStep: Step.AssertionStep): PartiallyAppliedExtraction = {
    copy(
      mainPremise = chainingStep.premises.head.statement,
      extractionPremises = extractionPremises ++ rewriteStep.premises.map(_.statement),
      rightRewrite = Some(ChainedRewriteStep(rewriteStep, chainingStep)))
  }
  def appendRightRewrite(rewriteStep: Step.AssertionStep, chainingStep: Step.AssertionStep): PartiallyAppliedExtraction = {
    copy(
      extractionPremises = extractionPremises ++ rewriteStep.premises.map(_.statement),
      conclusion = chainingStep.statement,
      rightRewrite = Some(ChainedRewriteStep(rewriteStep, chainingStep)))
  }

  def extractionDefinition: ExtractionDefinition = ExtractionDefinition(
    extractionStepInferences,
    reversalStep.map(_.inference),
    leftRewrite.map(_.rewriteStep.inference),
    rightRewrite.map(_.rewriteStep.inference))

  def allSteps: Seq[Step.AssertionStep] = extractionSteps.flatMap {
    case step: Step.AssertionStep => Seq(step)
    case rearrangement: ConjunctionRearrangement => rearrangement.steps
  } ++ reversalStep.toSeq
  def allInferences: Seq[Inference] = allSteps.map(_.inference)
  def finalise(implicit provingContext: ProvingContext): AppliedExtraction = {
    AppliedExtraction(
      ExtractionApplier.groupStepsByDefinition(extractionSteps ++ reversalStep.toSeq, reversalStep.nonEmpty),
      leftRewrite.toSeq ++ rightRewrite.toSeq,
      reversalStep.nonEmpty)
  }
}

object PartiallyAppliedExtraction {
  type ExtractionStep = Step.AssertionStep | ConjunctionRearrangement

  def initial(statement: Statement, variableTracker: VariableTracker): PartiallyAppliedExtraction = {
    PartiallyAppliedExtraction(statement, Nil, statement, Nil, None, None, None, variableTracker)
  }

  case class ChainedRewriteStep(rewriteStep: Step.AssertionStep, chainingStep: Step.AssertionStep) extends StepLike.Wrapper {
    override def substeps: Seq[Step.AssertionStep] = Seq(rewriteStep, chainingStep)
  }
}
