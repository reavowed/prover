package net.prover.proving.suggestions

import net.prover.proving.extraction.Extraction
import net.prover.controllers.BookService
import net.prover.controllers.models.*
import net.prover.model.*
import net.prover.model.proof.Step
import net.prover.model.unwrapping.{GeneralizationUnwrapper, UnwrappedStatement}

import scala.util.Try

object SuggestInferencesForExistingTarget {
  def apply(
    bookKey: String,
    chapterKey: String,
    theoremKey: String,
    proofIndex: Int,
    stepReference: PathData,
    searchText: String)(
    implicit bookService: BookService
  ): Try[Seq[PossibleInferenceWithTargets]] = {
    bookService.findStep[Step.TargetStep](bookKey, chapterKey, theoremKey, proofIndex, stepReference).map(implicit stepWithContext => {
      val possibleUnwrappedTargetStatements = UnwrappedStatement.getUnwrappedStatements(stepWithContext.step.statement)

      def findPossibleInference(inference: Inference): Option[PossibleInferenceWithTargets] = {
        val possibleTargets = for {
          possibleUnwrappedTargetStatement <- possibleUnwrappedTargetStatements
          possibleConclusions = Extraction.markBareDuplicates(stepWithContext.provingContext.inferenceExtractionsByInferenceId(inference.id))(using stepWithContext.provingContext)
            .filter(_._1.conclusion.calculateSubstitutions(possibleUnwrappedTargetStatement.statement).nonEmpty)
            .map { case (e, isBareDuplicate) => PossibleConclusionWithoutPremises(e.conclusion, e.premises, e.extractionDefinition.serialized, e.additionalVariableNames, isBareDuplicate) }
          if possibleConclusions.nonEmpty
        } yield PossibleTarget(
          possibleUnwrappedTargetStatement.statement,
          possibleUnwrappedTargetStatement.definitionSymbols,
          possibleUnwrappedTargetStatement.unwrappers.ofType[GeneralizationUnwrapper].map(_.variableName).map(Seq(_)),
          possibleConclusions)

        if (possibleTargets.nonEmpty)
          Some(PossibleInferenceWithTargets(inference.summary, possibleTargets))
        else
          None
      }

      def getConclusionComplexity(possibleConclusion: PossibleConclusion): Int = possibleConclusion.conclusion.structuralComplexity

      SuggestInferences(
        searchText,
        findPossibleInference,
        getConclusionComplexity)
    })
  }
}
