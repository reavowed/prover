package net.prover.refactoring

import net.prover.books.management.BookStateManager
import net.prover.entries.{StepWithContext, TypedStepWithContext}
import net.prover.model._
import net.prover.model.expressions.Statement
import net.prover.model.proof.{Premise, Step, StepProvingContext}
import net.prover.model.unwrapping.{DeductionUnwrapper, GeneralizationUnwrapper, Unwrapper}
import net.prover.proving.derivation.DefinitionDeconstruction
import net.prover.proving.extraction._
import net.prover.proving.fromExistingStatement.SuggestExistingStatementsBase
import net.prover.proving.rewrite.RewritePremise
import net.prover.theorems.{CompoundTheoremUpdater, GetReferencedPremises, RecalculateReferences}
import scalaz.Scalaz.Id

import scala.annotation.tailrec

object Reprove extends CompoundTheoremUpdater[Id] {
  def apply()(implicit bookStateManager: BookStateManager): Unit = {
    UpdateTheorems(_ => apply)
  }

  override def updateExistingStatementExtraction(
    step: Step.ExistingStatementExtractionStep,
    stepWithContext: StepWithContext
  ): Step = {
    // An extraction that starts by deconstructing a definition, and needs no derived premises, is better expressed as an
    // application of that definition's deconstruction. The deconstruction is normally grouped with the steps after it
    // into a DefinitionDeconstruction, but may also be a plain assertion.
    def isDefinitionDeconstruction(assertionStep: Step.AssertionStep): Boolean = {
      stepWithContext.provingContext.definitionDeconstructionInferenceIds.contains(assertionStep.inference.id)
    }
    def asInferenceExtraction(deconstructionStep: Step.AssertionStep, followingSteps: Seq[AppliedExtractionStep]): Step = {
      val replacement = Step.InferenceExtractionStep(AppliedInferenceExtraction(
        deconstructionStep,
        AppliedExtraction(followingSteps, step.extraction.chainedRewrites, step.extraction.endsInReversal)))
      RecalculateReferences(stepWithContext.withStep(replacement)).map(_._1).getOrElse(step)
    }
    step.extraction.extractionSteps match {
      case (assertionStep: Step.AssertionStep) +: otherSteps if isDefinitionDeconstruction(assertionStep) && step.premises.isEmpty =>
        asInferenceExtraction(assertionStep, otherSteps)

      case DefinitionDeconstruction(deconstructionStep, additionalSteps, _) +: otherSteps if isDefinitionDeconstruction(deconstructionStep) && step.premises.isEmpty =>
        asInferenceExtraction(deconstructionStep, additionalSteps ++ otherSteps)

      case _ =>
        reproveExistingStatementExtraction(
          GetReferencedPremises(step),
          step.statement,
          step.extraction.inferences)(
          stepWithContext.stepProvingContext
        ) getOrElse super.updateExistingStatementExtraction(step, stepWithContext)
    }
  }

  def reproveExistingStatementExtraction(
    premises: Seq[Premise],
    conclusion: Statement,
    extractionInferences: Seq[Inference])(
    implicit stepProvingContext: StepProvingContext
  ): Option[Step.ExistingStatementExtractionStep] = {
    for {
      (mainPremise, extractionPremises) <- premises.headAndTailOption
      extraction <- ExtractionCalculator.getPremiseExtractions(mainPremise.statement)
        .find(_.extractionDetails.allInferences == extractionInferences)
      baseSubstitutions = SuggestExistingStatementsBase.getBaseSubstitutions(stepProvingContext.stepContext)
      substitutionsAfterConclusion <- extraction.conclusion.calculateSubstitutions(conclusion, baseSubstitutions)
      zippedPremises <- extractionPremises.zipStrict(extraction.premises)
      substitutionsAfterExtractionPremises <- zippedPremises.foldLeft(Option(substitutionsAfterConclusion)) {
        case (so, (p1, p2)) => so.flatMap(s => p2.calculateSubstitutions(p1.statement, s))
      }
      substitutions <- substitutionsAfterExtractionPremises.confirmTotality(extraction.variableDefinitions)
      (_, stepOption, targets) <- ExtractionApplier.getPremiseExtractionStepWithPremises(
        mainPremise,
        extraction,
        substitutions,
        Some(extractionPremises.map(_.statement)),
        Some(conclusion)).toOption
      if targets.isEmpty
      step <- stepOption
      extractionStep <- step.asOptionalInstanceOf[Step.ExistingStatementExtractionStep]
    } yield extractionStep
  }

  override def updateInferenceWithPremiseDerivations(
    step: Step.InferenceWithPremiseDerivationsStep,
    stepWithContext: StepWithContext
  ): Step = {
    import stepWithContext.provingContext
    (
      for {
        premise <- step.premises.single
        if provingContext.substitutions.exists(_.inference == step.inference) ||
          provingContext.expansions.exists(_.inference == step.inference)
        assertion <- step.assertionStep.asOptionalInstanceOf[Step.AssertionStep]
      } yield Step.RewriteStep(RewritePremise.Known(premise), assertion)
    ) getOrElse super.updateInferenceWithPremiseDerivations(step, stepWithContext)
  }

  def apply(stepWithContext: TypedStepWithContext[Step.WithSubsteps], inference: Inference): Option[Step] = {
    import stepWithContext.stepProvingContext
    @tailrec def unwrap(stepsWithContext: Seq[StepWithContext], unwrappersSoFar: Seq[Unwrapper] = Nil): (Seq[StepWithContext], Seq[Unwrapper]) = {
      stepsWithContext match {
        case Seq(singleStepWithContext) =>
          singleStepWithContext.step match {
            case step@Step.GeneralizationStep(variableName, _, generalizationDefinition) =>
              unwrap(singleStepWithContext.forSubsteps(step).stepsWithContexts, unwrappersSoFar :+ GeneralizationUnwrapper(variableName, generalizationDefinition, stepWithContext.provingContext.specificationInferenceOption.get))
            case step@Step.DeductionStep(assumption, _, generalizationDefinition) =>
              unwrap(singleStepWithContext.forSubsteps(step).stepsWithContexts, unwrappersSoFar :+ DeductionUnwrapper(assumption, generalizationDefinition, stepWithContext.provingContext.deductionEliminationInferenceOption.get))
            case _ =>
              (stepsWithContext, unwrappersSoFar)
          }
        case _ =>
          (stepsWithContext, unwrappersSoFar)
      }
    }
    @tailrec def unwrapPremises(substeps: Seq[StepWithContext], premises: Seq[Statement], unwrappers: Seq[Unwrapper]): Seq[Statement] = {
      substeps match {
        case substep +: otherSubsteps =>
          GetReferencedPremises(substep).single.map(_.statement) match {
            case Some(premise) if premises.contains(premise) && unwrappers.addToStatement(substep.step.statement) == premise =>
              unwrapPremises(otherSubsteps, premises.map(p => if (p == premise) substep.step.statement else p), unwrappers)
            case _ =>
              premises
          }
        case Nil =>
          premises
      }
    }
    @tailrec def matchPremises(inferenceExtraction: InferenceExtraction, remainingExtractionPremises: Seq[Statement], premiseStatements: Seq[Statement], substitutionsSoFar: Seq[Substitutions.Possible]): Option[Substitutions] = {
      if (substitutionsSoFar.isEmpty)
        None
      else remainingExtractionPremises match {
        case premise +: otherPremises =>
          val newPossibleSubstitutions = premiseStatements.flatMap { premiseStatement =>
            substitutionsSoFar.mapCollect { s =>
              premise.calculateSubstitutions(premiseStatement, s)
            }
          }
          matchPremises(inferenceExtraction, otherPremises, premiseStatements, newPossibleSubstitutions)
        case Nil =>
          substitutionsSoFar.mapFind(_.confirmTotality(inferenceExtraction.variableDefinitions))
      }
    }
    def matchExtraction(inferenceExtraction: InferenceExtraction, premiseStatements: Seq[Statement], target: Statement): Option[Substitutions] = {
      matchPremises(
        inferenceExtraction,
        inferenceExtraction.premises,
        premiseStatements,
        inferenceExtraction.conclusion.calculateSubstitutions(target).toSeq)
    }
    val (substeps, unwrappers) = unwrap(stepWithContext.substeps.stepsWithContexts)
    val premises = unwrapPremises(substeps, GetReferencedPremises(stepWithContext).map(_.statement), unwrappers)
    val unwrappedResult = substeps.last.step.statement
    for {
      (extraction, substitutions) <- stepProvingContext.provingContext.inferenceExtractionsByInferenceId(inference.id)
        .mapFind(e => matchExtraction(e, premises, unwrappedResult).map(e -> _))
      (replacementStep, targets) <- ExtractionApplier.getInferenceExtractionStepWithPremises(
        extraction,
        substitutions,
        unwrappers,
        None,
        Some(unwrappedResult)).toOption
      if targets.isEmpty
      (updatedStep, _) <- RecalculateReferences(stepWithContext.withStep(replacementStep)).toOption
    } yield updatedStep
  }
}
