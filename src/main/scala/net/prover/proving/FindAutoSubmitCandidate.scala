package net.prover.proving

import net.prover.controllers.models.{AutoSubmitCandidate, PossibleConclusionWithPremises, SuggestedSubstitutions}
import net.prover.model.*
import net.prover.model.expressions.Statement
import net.prover.model.proof.StepProvingContext
import net.prover.model.unwrapping.UnwrappedStatement
import net.prover.proving.extraction.{ExtractionApplier, InferenceExtraction}

/**
  * Finds a premise choice for proving a target with an inference extraction that can safely be submitted without
  * oversight: it must fully determine the substitutions, and applying it must not add any new targets (every premise
  * is either already known or derivable from known statements).
  *
  * Candidates are tried in the same order as the premise matches in [[PossibleConclusionWithPremises]] - first the
  * conclusion on its own, then each match of each premise individually - and the first one that works is returned.
  */
object FindAutoSubmitCandidate {
  def apply(
    extraction: InferenceExtraction,
    unwrappedTarget: UnwrappedStatement,
    fullTarget: Statement)(
    implicit stepProvingContext: StepProvingContext
  ): Option[AutoSubmitCandidate] = {
    val wrappedStepProvingContext = unwrappedTarget.unwrappers.enhanceStepProvingContext
    for {
      possibleConclusion <- PossibleConclusionWithPremises.fromExtractionWithTarget(extraction, unwrappedTarget.statement)(using wrappedStepProvingContext)
      candidate <- getCandidates(possibleConclusion).find { case (_, substitutions) =>
        substitutions.confirmTotality.exists(leavesNoTargets(extraction, _, unwrappedTarget, fullTarget))
      }
    } yield candidate._1
  }

  private def getCandidates(possibleConclusion: PossibleConclusionWithPremises): LazyList[(AutoSubmitCandidate, SuggestedSubstitutions)] = {
    val withoutPremises = possibleConclusion.substitutions.map(AutoSubmitCandidate(None) -> _).to(LazyList)
    val withSinglePremise = for {
      (possiblePremise, premiseIndex) <- possibleConclusion.possiblePremises.to(LazyList).zipWithIndex
      (possibleMatch, matchIndex) <- possiblePremise.possibleMatches.to(LazyList).zipWithIndex
    } yield AutoSubmitCandidate(Some(AutoSubmitCandidate.PremiseMatchIndex(premiseIndex, matchIndex))) -> possibleMatch.substitutions
    withoutPremises ++ withSinglePremise
  }

  // Mirrors what ProveCurrentTarget does on submission, without saving anything
  private def leavesNoTargets(
    extraction: InferenceExtraction,
    substitutions: Substitutions,
    unwrappedTarget: UnwrappedStatement,
    fullTarget: Statement)(
    implicit stepProvingContext: StepProvingContext
  ): Boolean = {
    ExtractionApplier.getInferenceExtractionStepWithPremises(extraction, substitutions, unwrappedTarget.unwrappers, None, Some(unwrappedTarget.statement))
      .toOption
      .exists { case (step, targets) => targets.isEmpty && step.statement == fullTarget }
  }
}
