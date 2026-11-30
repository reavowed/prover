package net.prover.refactoring

import net.prover.books.management.BookStateManager
import net.prover.controllers.*
import net.prover.entries.{ProofWithContext, StepWithContext, TheoremWithContext, TypedStepWithContext}
import net.prover.exceptions.InferenceReplacementException
import net.prover.model.*
import net.prover.model.entries.Theorem
import net.prover.model.expressions.Statement
import net.prover.model.proof.{Premise, Step, StepContext, StepProvingContext}
import net.prover.proving.derivation.{DerivedStatement, SimpleDerivationStep}
import net.prover.proving.derivation.DerivedStatement.DerivationContext
import net.prover.proving.derivation.SimpleDerivationStep.toProofStep
import net.prover.proving.extraction.{AppliedInferenceExtraction, ExtractionApplier, InferenceExtraction}
import net.prover.proving.premiseFinding.DerivationOrTargetFinder
import net.prover.proving.rewrite.RewritePremise
import net.prover.theorems.{CompoundTheoremUpdater, GetReferencedPremises, RecalculateReferences}
import net.prover.util.FunctorTypes.*

import scala.util.{Failure, Success, Try}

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
      super.updateInferenceWithPremiseDerivations(step, stepWithContext).flatMap(recalculateReferencesIfChanged(_, stepWithContext))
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
        val extractionContext = RewritePremise.ByInference.extractionContext(premises, stepContext)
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

  override def updateRewriteStep(step: Step.RewriteStep, stepWithContext: StepWithContext): Try[Step] = {
    super.updateRewriteStep(step, stepWithContext).flatMap(recalculateReferencesIfChanged(_, stepWithContext))
  }

  override def updateExistingStatementExtraction(
    step: Step.ExistingStatementExtractionStep,
    stepWithContext: StepWithContext
  ): Try[Step] = {
    super.updateExistingStatementExtraction(step, stepWithContext).flatMap(recalculateReferencesIfChanged(_, stepWithContext))
  }

  /**
    * Replacing an inference within a derivation can change how many steps it flattens to, so any steps after it that
    * refer to its result need to be updated.
    */
  private def recalculateReferencesIfChanged(newStep: Step, stepWithContext: StepWithContext): Try[Step] = {
    if (newStep == stepWithContext.step)
      Success(newStep)
    else
      RecalculateReferences(stepWithContext.withStep(newStep)).map(_._1)
  }

  override protected def updateAssertion(
    step: Step.AssertionStep,
    stepContext: StepContext,
    proofWithContext: ProofWithContext
  ): Try[Step.AssertionStep] = {
    def stepWithContext(step: Step) = TypedStepWithContext(step, proofWithContext)(using summon, stepContext)
    if (step.inference == oldInference) {
      for {
        // Earlier parts of the same step may have been replaced, so the step's references may be out of date
        (recalculatedStep, _) <- RecalculateReferences(stepWithContext(step))
        newStep <- reproveExtractionAsStep(stepWithContext(recalculatedStep))
        newAssertion <- newStep.asOptionalInstanceOf[Step.AssertionStep]
          .failIfUndefined(InferenceReplacementException("Cannot replace this assertion with an elided step", stepContext, proofWithContext))
      } yield newAssertion
    } else {
      super.updateAssertion(step, stepContext, proofWithContext)
    }
  }

  override def updateDerivedStatementInContext(
    derivedStatement: DerivedStatement,
    context: DerivationContext,
    proofWithContext: ProofWithContext
  ): Try[(DerivedStatement, DerivationContext)] = {
    derivedStatement match {
      case ReplaceInference.SourcesAndFinalStep(sources, finalStep) if finalStep.toProofStep.inference == oldInference =>
        for {
          (newSources, contextAfterSources) <- updateSources(sources, context, proofWithContext)
          (newExtraction, premises) <- reproveFinalStep(finalStep, contextAfterSources.stepContext, proofWithContext)
          newDerivedStatement = ReplaceInference.replaceFinalStep(
            derivedStatement,
            newSources,
            getNecessarySources(newSources, newExtraction, premises),
            newExtraction)
          (result, _) <- RecalculateReferences.updateDerivedStatementInContext(newDerivedStatement, context, proofWithContext)
        } yield result
      case _ =>
        super.updateDerivedStatementInContext(derivedStatement, context, proofWithContext)
    }
  }

  private def updateSources(
    sources: Seq[DerivedStatement],
    context: DerivationContext,
    proofWithContext: ProofWithContext
  ): Try[(Seq[DerivedStatement], DerivationContext)] = {
    sources.foldLeft(Try((Seq.empty[DerivedStatement], context))) { case (resultSoFar, source) =>
      for {
        (sourcesSoFar, currentContext) <- resultSoFar
        (newSource, newContext) <- updateDerivedStatementInContext(source, currentContext, proofWithContext)
      } yield (sourcesSoFar :+ newSource, newContext)
    }
  }

  private def reproveFinalStep(
    finalStep: SimpleDerivationStep,
    stepContext: StepContext,
    proofWithContext: ProofWithContext
  ): Try[(AppliedInferenceExtraction, Seq[DerivedStatement])] = {
    for {
      // The sources of the step may have been replaced, so its references may be out of date
      (recalculatedStep, _) <- RecalculateReferences.updateSimpleDerivationStep(finalStep, stepContext, proofWithContext)
      stepWithContext = TypedStepWithContext(recalculatedStep.toProofStep, proofWithContext)(using summon, stepContext)
      result <- reproveExtraction(stepWithContext)
    } yield result
  }

  /**
    * The derivations that the new extraction needs: whichever of the existing sources it makes use of, followed by any
    * of its premises that they don't provide.
    */
  private def getNecessarySources(
    sources: Seq[DerivedStatement],
    extraction: AppliedInferenceExtraction,
    premises: Seq[DerivedStatement]
  ): Seq[DerivedStatement] = {
    val usedStatements = (GetReferencedPremises(extraction) ++ premises.flatMap(GetReferencedPremises(_))).map(_.statement).toSet
    def providedStatements(source: DerivedStatement) = source.derivationSteps.map(DerivedStatement.elementStatement) :+ source.statement
    val usedSources = sources.filter(providedStatements(_).exists(usedStatements.contains))
    val statementsFromSources = usedSources.flatMap(providedStatements)
    usedSources ++ premises.filterNot(p => statementsFromSources.contains(p.statement)).deduplicate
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

  /**
    * Matches a derivation that ends in the application of an inference to statements derived from other sources.
    */
  private object SourcesAndFinalStep {
    def unapply(derivation: DerivedStatement): Option[(Seq[DerivedStatement], SimpleDerivationStep)] = derivation match {
      case DerivedStatement.Simplified(source, simplification) => Some((Seq(source), simplification))
      case DerivedStatement.RelationRewritten(source, supportingPremise, rewrite) => Some((source +: supportingPremise.toSeq, rewrite))
      case DerivedStatement.Reversed(source, reversal) => Some((Seq(source), reversal))
      case DerivedStatement.Asserted(assertion) => Some((Nil, assertion))
      case DerivedStatement.Combined(components, combination) => Some((components, combination))
      case DerivedStatement.Composed(components, composition) => Some((components, composition))
      case DerivedStatement.Substituted(source, equality, substitution) => Some((Seq(source, equality), substitution))
      case DerivedStatement.Transitive(first, second, transitivity) => Some((Seq(first, second), transitivity))
      case _: DerivedStatement.Known | _: DerivedStatement.Extracted | _: DerivedStatement.Wrapped => None
    }
  }

  /**
    * Replaces the final step of a derivation. The derivation remains of the same kind if that kind of derivation can hold
    * the new step and the sources that it needs, and becomes a composition if not.
    */
  private def replaceFinalStep(
    derivation: DerivedStatement,
    originalSources: Seq[DerivedStatement],
    newSources: Seq[DerivedStatement],
    newExtraction: AppliedInferenceExtraction
  ): DerivedStatement = {
    val newStep: SimpleDerivationStep = if (newExtraction.extraction.nonEmpty) newExtraction else newExtraction.assertionStep
    val derivationOfSameKind = if (newSources == originalSources) {
      (derivation, newSources, newStep) match {
        case (_: DerivedStatement.Simplified, Seq(source), _) =>
          Some(DerivedStatement.Simplified(source, newExtraction))
        case (_: DerivedStatement.RelationRewritten, source +: supportingPremises, _) =>
          Some(DerivedStatement.RelationRewritten(source, supportingPremises.headOption, newExtraction))
        case (_: DerivedStatement.Reversed, Seq(source), assertion: Step.AssertionStep) =>
          Some(DerivedStatement.Reversed(source, assertion))
        case (_: DerivedStatement.Combined, components, assertion: Step.AssertionStep) =>
          Some(DerivedStatement.Combined(components, assertion))
        case (_: DerivedStatement.Substituted, Seq(source, equality), assertion: Step.AssertionStep) =>
          Some(DerivedStatement.Substituted(source, equality, assertion))
        case (_: DerivedStatement.Transitive, Seq(first, second), assertion: Step.AssertionStep) =>
          Some(DerivedStatement.Transitive(first, second, assertion))
        case _ =>
          None
      }
    } else None
    derivationOfSameKind.getOrElse {
      if (newSources.isEmpty) DerivedStatement.Asserted(newExtraction) else DerivedStatement.Composed(newSources, newStep)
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
