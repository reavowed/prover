package net.prover.controllers

import net.prover.controllers.models._
import net.prover.model._
import net.prover.model.proof._
import net.prover.model.unwrapping.{GeneralizationUnwrapper, UnwrappedStatement}
import net.prover.entries.TypedStepWithContext
import net.prover.proving.extraction.{Extraction, ExtractionDefinition, InferenceExtraction}
import net.prover.proving.fromExistingStatement.{SuggestExistingStatementsForCurrentTarget, SuggestExistingStatementsForNewTarget}
import net.prover.proving.suggestions.{InferenceFilter, SuggestInferencesForExistingTarget}
import net.prover.proving.{FindAutoSubmitCandidate, FindInference, ProveCurrentTarget, ProveNewTarget}
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.http.ResponseEntity
import org.springframework.web.bind.annotation._

import scala.util.Try

@RestController
@RequestMapping(Array("/books/{bookKey}/{chapterKey}/{theoremKey}/proofs/{proofIndex}/{stepPath}"))
class StepProvingController @Autowired() (implicit val bookService: BookService) {
  @GetMapping(value = Array("/suggestInferencesForExistingTarget"), produces = Array("application/json;charset=UTF-8"))
  def suggestInferencesForExistingTarget(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @PathVariable("proofIndex") proofIndex: Int,
    @PathVariable("stepPath") stepPath: PathData,
    @RequestParam("searchText") searchText: String
  ): ResponseEntity[?] = {
    SuggestInferencesForExistingTarget(bookKey, chapterKey, theoremKey, proofIndex, stepPath, searchText)
      .toResponseEntity
  }

  @GetMapping(value = Array("/possiblePremisesForCurrentTarget"), produces = Array("application/json;charset=UTF-8"))
  def getPossiblePremisesForCurrentTarget(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @PathVariable("proofIndex") proofIndex: Int,
    @PathVariable("stepPath") stepPath: PathData,
    @RequestParam("inferenceId") inferenceId: String,
    @RequestParam("targetUnwrappers") targetUnwrappers: Array[String],
    @RequestParam("conclusionExtractionDefinition") conclusionExtractionDefinition: ExtractionDefinition.Serialized
  ): ResponseEntity[_] = {
    bookService.findStep[Step.TargetStep](bookKey, chapterKey, theoremKey, proofIndex, stepPath).flatMap(implicit stepWithContext =>
      for {
        (possibleTarget, inferenceExtraction) <- findTargetAndExtraction(inferenceId, targetUnwrappers, conclusionExtractionDefinition)
      } yield PossibleConclusionWithPremises.fromExtractionWithTarget(inferenceExtraction, possibleTarget.statement)(possibleTarget.unwrappers.enhanceStepProvingContext)
    ).toResponseEntity
  }

  /** Requested separately from possiblePremisesForCurrentTarget, as finding premise derivations may be slow. */
  @GetMapping(value = Array("/autoSubmitCandidateForCurrentTarget"), produces = Array("application/json;charset=UTF-8"))
  def getAutoSubmitCandidateForCurrentTarget(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @PathVariable("proofIndex") proofIndex: Int,
    @PathVariable("stepPath") stepPath: PathData,
    @RequestParam("inferenceId") inferenceId: String,
    @RequestParam("targetUnwrappers") targetUnwrappers: Array[String],
    @RequestParam("conclusionExtractionDefinition") conclusionExtractionDefinition: ExtractionDefinition.Serialized
  ): ResponseEntity[_] = {
    bookService.findStep[Step.TargetStep](bookKey, chapterKey, theoremKey, proofIndex, stepPath).flatMap(implicit stepWithContext =>
      for {
        (possibleTarget, inferenceExtraction) <- findTargetAndExtraction(inferenceId, targetUnwrappers, conclusionExtractionDefinition)
      } yield FindAutoSubmitCandidate(inferenceExtraction, possibleTarget, stepWithContext.step.statement)
    ).toResponseEntity
  }

  private def findTargetAndExtraction(
    inferenceId: String,
    targetUnwrappers: Array[String],
    conclusionExtractionDefinition: ExtractionDefinition.Serialized)(
    implicit stepWithContext: TypedStepWithContext[Step.TargetStep]
  ): Try[(UnwrappedStatement, InferenceExtraction)] = {
    for {
      possibleTarget <- UnwrappedStatement.getUnwrappedStatements(stepWithContext.step.statement).find(_.unwrappers.map(_.definitionSymbol) == targetUnwrappers.toSeq).orBadRequest(s"Could not find target with unwrappers ${targetUnwrappers.mkString(", ")}")
      inferenceExtraction <- stepWithContext.provingContext.findInferenceExtraction(inferenceId, conclusionExtractionDefinition).orBadRequest(s"Could not find extraction")
    } yield (possibleTarget, inferenceExtraction)
  }

  @GetMapping(value = Array("/possibleInferencesForNewTarget"), produces = Array("application/json;charset=UTF-8"))
  def getPossibleInferencesForNewTarget(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @PathVariable("proofIndex") proofIndex: Int,
    @PathVariable("stepPath") stepPath: PathData,
    @RequestParam("searchText") searchText: String
  ): ResponseEntity[_] = {
    bookService.findStep[Step](bookKey, chapterKey, theoremKey, proofIndex, stepPath).map(implicit stepWithContext =>
      stepWithContext.provingContext.availableEntries.allInferences.filter(InferenceFilter(searchText).apply)
        .reverse
        .take(10)
        .map { inference =>
          val possibleConclusions = Extraction.markBareDuplicates(stepWithContext.provingContext.inferenceExtractionsByInferenceId(inference.id))(using stepWithContext.provingContext)
            .map { case (e, isBareDuplicate) => PossibleConclusionWithPremises.fromExtraction(e, None).copy(isBareDuplicate = isBareDuplicate) }
          PossibleInferenceWithConclusions(inference.summary, possibleConclusions)
        }
    ).toResponseEntity
  }

  @GetMapping(value = Array("/possibleConclusionsForCurrentTargetByPremise"), produces = Array("application/json;charset=UTF-8"))
  def getPossibleConclusionsForCurrentTargetByPremise(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @PathVariable("proofIndex") proofIndex: Int,
    @PathVariable("stepPath") stepPath: PathData,
    @RequestParam("serializedPremiseStatement") serializedPremiseStatement: String
  ): ResponseEntity[_] = {
    SuggestExistingStatementsForCurrentTarget(bookKey, chapterKey, theoremKey, proofIndex, stepPath, serializedPremiseStatement).toResponseEntity
  }

  @GetMapping(value = Array("/possibleConclusionsForNewTargetByPremise"), produces = Array("application/json;charset=UTF-8"))
  def getPossibleConclusionsForNewTargetByPremise(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @PathVariable("proofIndex") proofIndex: Int,
    @PathVariable("stepPath") stepPath: PathData,
    @RequestParam("serializedPremiseStatement") serializedPremiseStatement: String
  ): ResponseEntity[_] = {
    SuggestExistingStatementsForNewTarget(bookKey, chapterKey, theoremKey, proofIndex, stepPath, serializedPremiseStatement).toResponseEntity
  }

  @PutMapping
  def proveCurrentTarget(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @PathVariable("proofIndex") proofIndex: Int,
    @PathVariable("stepPath") stepReference: PathData,
    @RequestBody definition: StepDefinition
  ): ResponseEntity[_] = {
    ProveCurrentTarget(bookKey, chapterKey, theoremKey, proofIndex, stepReference, definition).toResponseEntity
  }

  @PostMapping(value = Array("/newTarget"))
  def addNewTarget(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @PathVariable("proofIndex") proofIndex: Int,
    @PathVariable("stepPath") stepReference: PathData,
    @RequestBody definition: StepDefinition
  ): ResponseEntity[_] = {
    ProveNewTarget(bookKey, chapterKey, theoremKey, proofIndex, stepReference, definition).toResponseEntity
  }
}
