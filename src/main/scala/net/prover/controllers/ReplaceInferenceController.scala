package net.prover.controllers

import net.prover.books.management.BookStateManager
import net.prover.controllers.models.{InferenceSuggestion, TheoremSuggestion}
import net.prover.exceptions.{BadRequestException, InferenceReplacementException}
import net.prover.model.entries.Theorem
import net.prover.model.{AvailableEntries, Inference}
import net.prover.proving.suggestions.InferenceFilter
import net.prover.refactoring.ReplaceInference
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.http.{HttpStatus, ResponseEntity}
import org.springframework.web.bind.annotation.{GetMapping, PathVariable, PostMapping, RequestMapping, RequestParam, RestController}
import scalaz.Id.Id

import scala.util.{Failure, Try}

@RestController
@RequestMapping(Array("/replaceInference"))
class ReplaceInferenceController @Autowired() (implicit bookService: BookService, bookStateManager: BookStateManager) extends ReactViews {
  @GetMapping(produces = Array("text/html;charset=UTF-8"))
  def getReplaceInferencePage(): ResponseEntity[_] = {
    val availableEntries = bookStateManager.globalContext.definitions.allAvailableEntries
    new ResponseEntity(createReactView("ReplaceInferencePage", "Replace Inference", getGeneralDisplayProps(availableEntries)), HttpStatus.OK)
  }

  @GetMapping(value = Array("/suggestTheorems"), produces = Array("application/json;charset=UTF-8"))
  def suggestTheorems(@RequestParam("searchText") searchText: String): ResponseEntity[_] = {
    Try {
      selectSuggestions(bookStateManager.globalContext.allTheorems, searchText)(_.theorem).map { theoremWithContext =>
        TheoremSuggestion(
          theoremWithContext.theorem.summary,
          theoremWithContext.chapterWithContext.bookWithContext.bookKey,
          theoremWithContext.chapterWithContext.chapterKey,
          theoremWithContext.entryKey)
      }
    }.toResponseEntity
  }

  @GetMapping(value = Array("/suggestOldInferences"), produces = Array("application/json;charset=UTF-8"))
  def suggestOldInferences(@RequestParam("searchText") searchText: String): ResponseEntity[_] = {
    Try(suggestOldInferences(bookStateManager.globalContext.definitions.allAvailableEntries, searchText)).toResponseEntity
  }

  @GetMapping(value = Array("/{bookKey}/{chapterKey}/{theoremKey}/suggestOldInferences"), produces = Array("application/json;charset=UTF-8"))
  def suggestOldInferencesInTheorem(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @RequestParam("searchText") searchText: String
  ): ResponseEntity[_] = {
    bookService.findEntry[Theorem](bookKey, chapterKey, theoremKey)
      .map(theoremWithContext => suggestOldInferences(theoremWithContext.availableEntries, searchText))
      .toResponseEntity
  }

  @GetMapping(value = Array("/suggestNewInferences"), produces = Array("application/json;charset=UTF-8"))
  def suggestNewInferences(@RequestParam("searchText") searchText: String): ResponseEntity[_] = {
    Try(suggestNewInferences(bookStateManager.globalContext.definitions.allAvailableEntries, searchText)).toResponseEntity
  }

  @GetMapping(value = Array("/{bookKey}/{chapterKey}/{theoremKey}/suggestNewInferences"), produces = Array("application/json;charset=UTF-8"))
  def suggestNewInferencesInTheorem(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @RequestParam("searchText") searchText: String
  ): ResponseEntity[_] = {
    bookService.findEntry[Theorem](bookKey, chapterKey, theoremKey)
      .map(theoremWithContext => suggestNewInferences(theoremWithContext.availableEntries, searchText))
      .toResponseEntity
  }

  private def suggestOldInferences(availableEntries: AvailableEntries, searchText: String): Seq[InferenceSuggestion] = {
    // Include ignored theorems, as existing proofs can still cite them
    suggestInferences(availableEntries.allInferencesWithContext.map(_._1), searchText)
  }

  private def suggestNewInferences(availableEntries: AvailableEntries, searchText: String): Seq[InferenceSuggestion] = {
    suggestInferences(availableEntries.allInferences, searchText)
  }

  private def suggestInferences(inferences: Seq[Inference], searchText: String): Seq[InferenceSuggestion] = {
    selectSuggestions(inferences, searchText)(identity).map(inference => InferenceSuggestion(inference.summary))
  }

  /** The latest matches, as when proving, except that exact matches come first so that they can always be selected. */
  private def selectSuggestions[T](values: Seq[T], searchText: String)(getInference: T => Inference): Seq[T] = {
    val inferenceFilter = InferenceFilter(searchText)
    values
      .filter(value => inferenceFilter(getInference(value)))
      .reverse
      .distinctBy(getInference(_).id)
      .sortBy(value => !getInference(value).name.equalsIgnoreCase(searchText.trim))
      .take(10)
  }

  @PostMapping
  def replaceInference(
    @RequestParam("old") oldInferenceId: String,
    @RequestParam("new") newInferenceId: String
  ): ResponseEntity[_] = {
    (for {
      _ <- validateReplacement(bookStateManager.globalContext.definitions.allAvailableEntries, oldInferenceId, newInferenceId)
      _ <- reportReplacementFailure(Try(ReplaceInference(oldInferenceId, newInferenceId)))
    } yield ()).toResponseEntity
  }

  @PostMapping(value = Array("/{bookKey}/{chapterKey}/{theoremKey}"))
  def replaceInferenceInTheorem(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @RequestParam("old") oldInferenceId: String,
    @RequestParam("new") newInferenceId: String
  ): ResponseEntity[_] = {
    reportReplacementFailure(bookService.modifyTheorem[Id](bookKey, chapterKey, theoremKey) { theoremWithContext =>
      for {
        _ <- validateReplacement(theoremWithContext.availableEntries, oldInferenceId, newInferenceId)
        theorem <- ReplaceInference(theoremWithContext, oldInferenceId, newInferenceId)
      } yield theorem
    }).map(_ => ()).toResponseEntity
  }

  private def validateReplacement(availableEntries: AvailableEntries, oldInferenceId: String, newInferenceId: String): Try[Unit] = {
    for {
      _ <- availableEntries.inferencesById.get(oldInferenceId).orNotFound(s"Inference $oldInferenceId")
      _ <- availableEntries.inferencesById.get(newInferenceId).orNotFound(s"Inference $newInferenceId")
      _ <- (oldInferenceId != newInferenceId).orBadRequest("Cannot replace an inference with itself")
    } yield ()
  }

  private def reportReplacementFailure[T](result: Try[T]): Try[T] = result.recoverWith {
    case e: InferenceReplacementException => Failure(BadRequestException(e.getMessage))
  }
}
