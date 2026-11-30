package net.prover.controllers

import net.prover.books.management.BookStateManager
import net.prover.controllers.models.InferenceSuggestion
import net.prover.model.TestDefinitions.*
import net.prover.model.VariableDefinitions
import net.prover.model.entries.{ChapterEntry, Theorem}
import net.prover.model.proof.Step
import org.mockito.Mockito
import org.springframework.http.{HttpStatus, ResponseEntity}

class OperationsControllerSpec extends ControllerSpec with InMemoryBooks {
  private val variables: VariableDefinitions = getVariableDefinitions(Seq(φ -> 0, ψ -> 0), Nil)
  private val reiteration = createInference("Reiteration", Seq(φ), φ)
  private val extendedReiteration = createInference("Reiteration of Conjunction", Seq(Conjunction(φ, ψ)), Conjunction(φ, ψ))
  private val ignoredTheorem = Theorem("Ignored Reiteration", variables, Seq(φ, ψ), φ, Seq(Theorem.Proof(Seq(Step.TargetStep(φ)))), ignored = true)
  private val entries: Seq[ChapterEntry] = Seq(Conjunction, reiteration, extendedReiteration, ignoredTheorem)

  private def createController(): OperationsController = {
    val books = new Books(entries)
    val bookStateManager = mock[BookStateManager]
    Mockito.when(bookStateManager.globalContext).thenReturn(books.globalContext)
    new OperationsController()(using books.bookService, bookStateManager)
  }
  private def getSuggestedNames(response: ResponseEntity[_]): Seq[String] = {
    response.getBody.asInstanceOf[Seq[InferenceSuggestion]].map(_.inference.name)
  }

  "suggesting inferences to replace" should {
    "put an exact match first" in {
      getSuggestedNames(createController().suggestNewInferences("reiteration")) must beEqualTo(Seq("Reiteration", "Reiteration of Conjunction"))
    }
    "only include ignored theorems as the old inference" in {
      val controller = createController()
      (getSuggestedNames(controller.suggestOldInferences("ignored")) must beEqualTo(Seq("Ignored Reiteration"))) and
        (getSuggestedNames(controller.suggestNewInferences("ignored")) must beEmpty)
    }
  }

  "replacing an inference" should {
    "give a not found response for an unknown inference" in {
      createController().replaceInference(reiteration.id, "unknown").getStatusCode must beEqualTo(HttpStatus.NOT_FOUND)
    }
    "be rejected if the inferences are the same" in {
      createController().replaceInference(reiteration.id, reiteration.id).getStatusCode must beEqualTo(HttpStatus.BAD_REQUEST)
    }
  }
}
