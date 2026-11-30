package net.prover.controllers

import net.prover.books.management.BookStateManager
import net.prover.controllers.models.InferenceSuggestion
import net.prover.exceptions.{BadRequestException, InferenceReplacementException}
import net.prover.model.Inference
import net.prover.proving.suggestions.InferenceFilter
import net.prover.refactoring.{RederivePremises, ReplaceElidedSteps, ReplaceInference, Reprove}
import net.prover.theorems.{ClearInference, RecalculateReferences}
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.http.{HttpStatus, ResponseEntity}
import org.springframework.web.bind.annotation.{GetMapping, PathVariable, PostMapping, RequestMapping, RequestParam, RestController}
import scalaz.Id.Id

import scala.util.{Failure, Try}

@RestController
@RequestMapping(Array("/"))
class OperationsController @Autowired() (implicit bookService: BookService, bookStateManager: BookStateManager) extends ReactViews {
  @GetMapping(value = Array("recalculateReferences"))
  def recalculateReferences(): Unit = {
    RecalculateReferences()
  }

  @GetMapping(value = Array("replaceElidedSteps"))
  def replaceElidedSteps(): Unit = {
    ReplaceElidedSteps()
  }

  @GetMapping(Array("/replaceElidedSteps/{bookKey}/{chapterKey}/{theoremKey}"))
  def replaceElidedSteps(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String
  ): Unit = {
    bookService.modifyTheorem[Id](bookKey, chapterKey, theoremKey) { theoremWithContext =>
      Try {
        ReplaceElidedSteps(theoremWithContext)
      }
    }
  }

  @GetMapping(Array("/reprove"))
  def reprove(): Unit = {
    Reprove()
  }

  @GetMapping(Array("/reprove/{bookKey}/{chapterKey}/{theoremKey}"))
  def reprove(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String
  ): Unit = {
    bookService.modifyTheorem[Id](bookKey, chapterKey, theoremKey) { theoremWithContext =>
      Try {
        Reprove(theoremWithContext)
      }
    }
  }

  @GetMapping(value = Array("rederivePremises"))
  def rederivePremises(
    @RequestParam(value = "inference", required = false) inferenceId: String
  ): Unit = {
    (Option(inferenceId) match {
      case Some(inferenceId) =>
        for {
          theorem <- bookStateManager.globalContext.allTheorems.find(_.theorem.id == inferenceId)
            .orNotFound(s"Theorem with id ${inferenceId}")
          _ <- bookService.modifyTheorem[Id](
            theorem.chapterWithContext.bookWithContext.bookKey,
            theorem.chapterWithContext.chapterKey,
            theorem.entryKey)(theoremWithContext => Try { RederivePremises(theoremWithContext) })
        } yield "Updated"
      case None =>
        Try { RederivePremises() }
    }).toResponseEntity
  }

  @GetMapping(value = Array("replaceInference"), produces = Array("text/html;charset=UTF-8"))
  def getReplaceInferencePage(): ResponseEntity[_] = {
    val availableEntries = bookStateManager.globalContext.definitions.allAvailableEntries
    new ResponseEntity(createReactView("ReplaceInferencePage", "Replace Inference", getGeneralDisplayProps(availableEntries)), HttpStatus.OK)
  }

  @GetMapping(value = Array("replaceInference/suggestOldInferences"), produces = Array("application/json;charset=UTF-8"))
  def suggestOldInferences(@RequestParam("searchText") searchText: String): ResponseEntity[_] = {
    // Include ignored theorems, as existing proofs can still cite them
    val inferences = bookStateManager.globalContext.definitions.allAvailableEntries.allInferencesWithContext.map(_._1)
    Try(suggestInferences(inferences, searchText)).toResponseEntity
  }

  @GetMapping(value = Array("replaceInference/suggestNewInferences"), produces = Array("application/json;charset=UTF-8"))
  def suggestNewInferences(@RequestParam("searchText") searchText: String): ResponseEntity[_] = {
    Try(suggestInferences(bookStateManager.globalContext.definitions.allInferences, searchText)).toResponseEntity
  }

  /** The latest matches, as when proving, except that exact matches come first so that they can always be selected. */
  private def suggestInferences(inferences: Seq[Inference], searchText: String): Seq[InferenceSuggestion] = {
    inferences
      .filter(InferenceFilter(searchText).apply)
      .reverse
      .distinctBy(_.id)
      .sortBy(inference => !inference.name.equalsIgnoreCase(searchText.trim))
      .take(10)
      .map(inference => InferenceSuggestion(inference.summary))
  }

  @PostMapping(value = Array("replaceInference"))
  def replaceInference(
    @RequestParam("old") oldInferenceId: String,
    @RequestParam("new") newInferenceId: String
  ): ResponseEntity[_] = {
    val inferencesById = bookStateManager.globalContext.definitions.allAvailableEntries.inferencesById
    (for {
      _ <- inferencesById.get(oldInferenceId).orNotFound(s"Inference $oldInferenceId")
      _ <- inferencesById.get(newInferenceId).orNotFound(s"Inference $newInferenceId")
      _ <- (oldInferenceId != newInferenceId).orBadRequest("Cannot replace an inference with itself")
      _ <- Try(ReplaceInference(oldInferenceId, newInferenceId)).recoverWith {
        case e: InferenceReplacementException => Failure(BadRequestException(e.getMessage))
      }
    } yield ()).toResponseEntity
  }

  @GetMapping(value = Array("replaceInference/{bookKey}/{chapterKey}/{theoremKey}"))
  def replaceInferenceInTheorem(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("theoremKey") theoremKey: String,
    @RequestParam("old") oldInferenceId: String,
    @RequestParam("new") newInferenceId: String
  ): Unit = {
    bookService.modifyTheorem[Id](bookKey, chapterKey, theoremKey) { theoremWithContext =>
      ReplaceInference(theoremWithContext, oldInferenceId, newInferenceId)
    }.get
  }

  @GetMapping(value = Array("clearInference"))
  def clearInference(
    @RequestParam("id") inferenceId: String
  ): Unit = {
    ClearInference(inferenceId)
  }
}
