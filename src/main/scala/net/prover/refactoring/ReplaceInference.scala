package net.prover.refactoring

import net.prover.books.management.BookStateManager
import net.prover.controllers.*
import net.prover.entries.{ProofWithContext, StepWithContext, TheoremWithContext, TypedStepWithContext}
import net.prover.exceptions.InferenceReplacementException
import net.prover.model.*
import net.prover.model.entries.Theorem
import net.prover.model.expressions.Statement
import net.prover.model.proof.{Premise, Step, StepContext, StepProvingContext}
import net.prover.proving.derivation.DerivedStatement
import net.prover.proving.extraction.{AppliedInferenceExtraction, ExtractionApplier, InferenceExtraction}
import net.prover.proving.premiseFinding.DerivationOrTargetFinder
import net.prover.proving.rewrite.RewritePremise
import net.prover.theorems.{CompoundTheoremUpdater, GetReferencedPremises, RecalculateReferences}
import net.prover.util.FunctorTypes.*

import scala.util.{Failure, Try}

case class ReplaceInference(oldInference: Inference, newInference: Inference) extends CompoundTheoremUpdater[Try] {
  override def updateAssertion(
    step: Step.AssertionStep,
    stepWithContext: StepWithContext
  ): Try[Step] = {
    if (step.inference == oldInference) {
      reproveExtractionAsStep(stepWithContext)
    } else {
      super.updateAssertion(step, stepWithContext)
    }
  }

  override def updateInferenceExtraction(
    step: Step.InferenceExtractionStep,
    stepWithContext: StepWithContext
  ): Try[Step] = {
    if (step.inference == oldInference) {
      reproveExtractionAsStep(stepWithContext)
    } else {
      super.updateInferenceExtraction(step, stepWithContext)
    }
  }

  override def updateInferenceWithPremiseDerivations(
    step: Step.InferenceWithPremiseDerivationsStep,
    stepWithContext: StepWithContext
  ): Try[Step] = {
    if (step.inference == oldInference) {
      // Match the premises of the assertion itself, some of which are derived within this step, rather than the premises
      // that they're derived from
      val assertionContext = stepWithContext.stepContext.forChild().addSteps(step.premises.flatMap(_.toProofSteps))
      val assertionWithContext = TypedStepWithContext(step.assertionStep, stepWithContext.proofWithContext)(using summon, assertionContext)
      reproveExtractionAsStep(stepWithContext, GetReferencedPremises(assertionWithContext))
    } else {
      super.updateInferenceWithPremiseDerivations(step, stepWithContext)
    }
  }

  override def updateRewritePremise(
    rewritePremise: RewritePremise,
    stepContext: StepContext,
    proofWithContext: ProofWithContext
  ): Try[RewritePremise] = {
    rewritePremise match {
      case RewritePremise.ByInference(premises, extraction) if extraction.inference == oldInference =>
        // As for a step with premise derivations, match the premises of the extraction itself
        val extractionContext = stepContext.forChild().addSteps(premises.flatMap(_.toProofSteps))
        val oldPremises = GetReferencedPremises.removeInternalPremises(GetReferencedPremises(extraction), extractionContext)
        for {
          (newExtraction, newPremises) <- reproveExtraction(Some(oldPremises), extraction.statement)(stepContext, proofWithContext)
          premise <- RecalculateReferences.updateRewritePremise(
            RewritePremise.ByInference(newPremises, newExtraction),
            stepContext,
            proofWithContext).map(_._1)
        } yield premise
      case RewritePremise.Known(ReplaceInference.SingleAssertion(step)) if step.inference == oldInference =>
        val stepWithContext = TypedStepWithContext(step, proofWithContext)(using summon, stepContext.forChild())
        for {
          (newExtraction, newPremises) <- reproveExtraction(stepWithContext)
          premise <- RecalculateReferences.updateRewritePremise(
            RewritePremise.ByInference(newPremises, newExtraction),
            stepContext,
            proofWithContext).map(_._1)
        } yield premise
      case _ =>
        super.updateRewritePremise(rewritePremise, stepContext, proofWithContext)
    }
  }

  override def updateAppliedInferenceExtraction(
    appliedInferenceExtraction: AppliedInferenceExtraction,
    stepContext: StepContext,
    proofWithContext: ProofWithContext
  ): Try[AppliedInferenceExtraction] = {
    if (appliedInferenceExtraction.inference == oldInference) {
      for {
        (newAppliedExtraction, premises) <- reproveExtraction(appliedInferenceExtraction, stepContext, proofWithContext)
        _ <- premises.isEmpty.orException(
          InferenceReplacementException("Could not apply extraction without premises", stepContext, proofWithContext))
        updatedExtraction <- RecalculateReferences.updateAppliedInferenceExtraction(newAppliedExtraction, stepContext, proofWithContext).map(_._1)
      } yield updatedExtraction
    } else
      super.updateAppliedInferenceExtraction(appliedInferenceExtraction, stepContext, proofWithContext)
  }

  private def reproveExtractionAsStep(
    stepWithContext: StepWithContext
  ): Try[Step] = {
    reproveExtractionAsStep(stepWithContext, GetReferencedPremises(stepWithContext))
  }

  private def reproveExtractionAsStep(
    stepWithContext: StepWithContext,
    oldPremises: Seq[Premise]
  ): Try[Step] = {
    for {
      (appliedExtraction, premises) <- reproveExtraction(
        Some(oldPremises),
        stepWithContext.step.statement)(
        stepWithContext.stepContext,
        stepWithContext.proofWithContext)
      step = Step.InferenceWithPremiseDerivationsStep.ifNecessary(premises, appliedExtraction.toProofStep)
      updatedStep <- RecalculateReferences(stepWithContext.withStep(step)).map(_._1)
    } yield updatedStep
  }

  private def reproveExtraction(
    stepWithContext: StepWithContext
  ): Try[(AppliedInferenceExtraction, Seq[DerivedStatement])] = {
    reproveExtraction(
      Some(GetReferencedPremises(stepWithContext)),
      stepWithContext.step.statement)(
      stepWithContext.stepContext,
      stepWithContext.proofWithContext)
  }

  private def reproveExtraction(
    appliedInferenceExtraction: AppliedInferenceExtraction,
    stepContext: StepContext,
    proofWithContext: ProofWithContext
  ): Try[(AppliedInferenceExtraction, Seq[DerivedStatement])] = {
    reproveExtraction(
      Some(GetReferencedPremises.removeInternalPremises(GetReferencedPremises(appliedInferenceExtraction), stepContext)),
      appliedInferenceExtraction.statement)(
      stepContext,
      proofWithContext)
  }

  def reproveExtraction(
    premisesOption: Option[Seq[Premise]],
    conclusion: Statement)(
    implicit stepContext: StepContext,
    proofWithContext: ProofWithContext
  ): Try[(AppliedInferenceExtraction, Seq[DerivedStatement])] = {
    import proofWithContext.provingContext
    def applyExtraction(inferenceExtraction: InferenceExtraction, substitutions: Substitutions): Try[(AppliedInferenceExtraction, Seq[DerivedStatement])] = {
      for {
        (appliedExtraction, requiredPremises) <- ExtractionApplier.applyInferenceExtractionWithoutPremises(inferenceExtraction, substitutions)
          .failIfUndefined(InferenceReplacementException("Could not apply extraction", stepContext, proofWithContext))
        (derivedStatements, targetSteps) = DerivationOrTargetFinder.findDerivationsOrTargets(
          requiredPremises)(
          new StepProvingContext)
        _ <- targetSteps.isEmpty.orFail(InferenceReplacementException("New extraction required targets", stepContext, proofWithContext))
      } yield (appliedExtraction, derivedStatements)
    }
    // Try each matching extraction in turn, reporting the failure of the most preferred one if none of them work
    val attempts = getExtractions(premisesOption, conclusion).iterator.map(applyExtraction.tupled)
    if (!attempts.hasNext) {
      Failure(InferenceReplacementException("Could not find extraction", stepContext, proofWithContext))
    } else {
      val firstAttempt = attempts.next()
      if (firstAttempt.isSuccess) firstAttempt else attempts.find(_.isSuccess).getOrElse(firstAttempt)
    }
  }

  /**
    * The extractions of the new inference that match the step being replaced, most preferred first. Extractions that
    * go through a qualified definition (e.g. "Definition of Commutative on A") are preferred to those that use the bare
    * definition, as they state their result in terms of the qualifier's variables rather than the terms they stand for.
    */
  private def getExtractions(
    premisesOption: Option[Seq[Premise]],
    conclusion: Statement)(
    implicit stepContext: StepContext,
    proofWithContext: ProofWithContext
  ): Seq[(InferenceExtraction, Substitutions)] = {
    import proofWithContext.provingContext
    def usesQualifiedDefinition(inferenceExtraction: InferenceExtraction): Boolean = {
      inferenceExtraction.extractionDefinition.extractionInferences.exists(i => provingContext.qualifiedDeconstructionInferenceIds.contains(i.id))
    }
    (for {
      inferenceExtraction <- provingContext.inferenceExtractionsByInferenceId(newInference.id)
      substitutionsAfterConclusion <- inferenceExtraction.conclusion
        .calculateSubstitutions(conclusion)
        .toSeq
      possibleFinalSubstitutions = substitutionsAfterConclusion.confirmTotality(inferenceExtraction.variableDefinitions)
      substitutionsAfterPremises <- premisesOption match {
        case Some(premises) if possibleFinalSubstitutions.isEmpty =>
          matchPremises(inferenceExtraction.premises, premises.map(_.statement), substitutionsAfterConclusion)
        case _ =>
          Seq(substitutionsAfterConclusion)
      }
      substitutions <- substitutionsAfterPremises.confirmTotality(inferenceExtraction.variableDefinitions).toSeq
    } yield (inferenceExtraction, substitutions)).sortBy { case (inferenceExtraction, _) => !usesQualifiedDefinition(inferenceExtraction) }
  }

  /**
    * The ways of matching each of the old step's premises to a different premise of the extraction, in order. The
    * extraction may have further premises that aren't matched - e.g. the "∘ is a binary operation on A" premise of an
    * extraction of "Definition of Commutative on A" - which are derived like any other required premise.
    */
  private def matchPremises(
    extractionPremises: Seq[Statement],
    premises: Seq[Statement],
    substitutions: Substitutions.Possible)(
    implicit stepContext: StepContext
  ): Seq[Substitutions.Possible] = {
    premises match {
      case Nil =>
        Seq(substitutions)
      case premise +: otherPremises =>
        for {
          (extractionPremise, index) <- extractionPremises.zipWithIndex
          substitutionsAfterPremise <- extractionPremise.calculateSubstitutions(premise, substitutions).toSeq
          result <- matchPremises(extractionPremises.drop(index + 1), otherPremises, substitutionsAfterPremise)
        } yield result
    }
  }

  override def updateNaming(
    step: Step.NamingStep,
    stepWithContext: StepWithContext
  ): Try[Step] = {
    if (step.inference == oldInference) {
      import step.*
      val assertion = Step.AssertionStep(statement, inference, premises, substitutions)
      for {
        updatedStep <- updateAssertion(assertion, stepWithContext)
        updatedAssertion <- updatedStep.asOptionalInstanceOf[Step.AssertionStep].failIfUndefined(InferenceReplacementException("Cannot replace naming with an elided step", stepWithContext))
        updatedSubsteps <- apply(stepWithContext.forSubsteps(step))
      } yield Step.NamingStep(
        variableName,
        assumption,
        statement,
        updatedSubsteps,
        updatedAssertion.inference,
        updatedAssertion.premises,
        updatedAssertion.substitutions,
        generalizationDefinition,
        deductionDefinition
      )
    } else super.updateNaming(step, stepWithContext)
  }

  override def updateElided(
    step: Step.ElidedStep,
    stepWithContext: StepWithContext
  ): Try[Step] = {
    import step.*
    if (highlightedInference.contains(oldInference)) {
      for {
        updatedSubsteps <- apply(stepWithContext.forSubsteps(step))
      } yield step.copy(highlightedInference = Some(newInference.summary), substeps = updatedSubsteps)
    } else {
      super.updateElided(step, stepWithContext)
    }
  }
}

object ReplaceInference {
  /**
    * Matches a derivation that consists of a single assertion.
    */
  private object SingleAssertion {
    def unapply(derivation: DerivedStatement): Option[Step.AssertionStep] = derivation.derivationSteps match {
      case Seq(step: Step.AssertionStep) => Some(step)
      case _ => None
    }
  }

  def apply(
    oldInferenceId: String,
    newInferenceId: String)(
    implicit bookStateManager: BookStateManager
  ): Unit = {
    UpdateTheorems(globalContext => {
      val oldInference = globalContext.definitions.allAvailableEntries.inferencesById(oldInferenceId)
      val newInference = globalContext.definitions.allAvailableEntries.inferencesById(newInferenceId)
      ReplaceInference(oldInference, newInference)(_).get
    })
  }
  def apply(
    theoremWithContext: TheoremWithContext,
    oldInferenceId: String,
    newInferenceId: String
  ): Try[Theorem] = {
    val oldInference = theoremWithContext.globalContext.definitions.allAvailableEntries.inferencesById(oldInferenceId)
    val newInference = theoremWithContext.globalContext.definitions.allAvailableEntries.inferencesById(newInferenceId)
    ReplaceInference(oldInference, newInference)(theoremWithContext)
  }
}
