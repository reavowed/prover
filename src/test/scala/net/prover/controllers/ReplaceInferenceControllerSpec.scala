package net.prover.controllers

import net.prover.books.management.BookStateManager
import net.prover.controllers.models.{InferenceSuggestion, TheoremSuggestion}
import net.prover.model.TestDefinitions.*
import net.prover.model.{Substitutions, VariableDefinitions}
import net.prover.model.entries.{ChapterEntry, Theorem}
import net.prover.model.expressions.Statement
import net.prover.model.proof.{Premise, Step}
import net.prover.theorems.GetReferencedInferences
import org.mockito.Mockito
import org.springframework.http.{HttpStatus, ResponseEntity}

class ReplaceInferenceControllerSpec extends ControllerSpec with InMemoryBooks {
  private val variables: VariableDefinitions = getVariableDefinitions(Seq(φ -> 0, ψ -> 0), Nil)
  private val reiteration = createInference("Reiteration", Seq(φ), φ)
  private val extendedReiteration = createInference("Reiteration of Conjunction", Seq(Conjunction(φ, ψ)), Conjunction(φ, ψ))
  private val ignoredTheorem = Theorem("Ignored Reiteration", variables, Seq(φ, ψ), φ, Seq(Theorem.Proof(Seq(Step.TargetStep(φ)))), ignored = true)
  private val entries: Seq[ChapterEntry] = Seq(Conjunction, reiteration, extendedReiteration, ignoredTheorem)

  private val reversalWithExtraPremise = createInference("Reversal with Extra Premise", Seq(Conjunction(φ, ψ), φ), Conjunction(ψ, φ))
  private val reversal = createInference("Reversal", Seq(Conjunction(φ, ψ)), Conjunction(ψ, φ))
  private val unrelatedInference = createInference("Unrelated", Seq(φ), Implication(ψ, φ))
  private val citingPremises: Seq[Statement] = Seq(Conjunction(φ, ψ), φ, ψ)
  private val citingTheorem = Theorem("Citing Theorem", variables, citingPremises, Conjunction(ψ, φ), Seq(Theorem.Proof(Seq(
    Step.AssertionStep(Conjunction(ψ, φ), reversalWithExtraPremise.summary, citingPremises.take(2).map(Premise.Pending(_)), Substitutions(Seq(φ, ψ), Nil))))))
  private val laterInference = createInference("Later", Seq(Conjunction(φ, ψ)), φ)
  private val citingEntries: Seq[ChapterEntry] = Seq(Conjunction, Implication, reversalWithExtraPremise, reversal, unrelatedInference, citingTheorem, laterInference)

  private def createController(books: Books = new Books(entries)): ReplaceInferenceController = {
    val bookStateManager = mock[BookStateManager]
    Mockito.when(bookStateManager.globalContext).thenReturn(books.globalContext)
    new ReplaceInferenceController()(using books.bookService, bookStateManager)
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

  "suggesting theorems" should {
    "give the keys of the theorem" in {
      val books = new Books(entries)
      createController().suggestTheorems("ignored").getBody must beEqualTo(
        Seq(TheoremSuggestion(ignoredTheorem.summary, books.bookKey, books.chapterKey, books.getEntryKey("Ignored Reiteration"))))
    }
  }

  "replacing an inference in a single theorem" should {
    val books = new Books(citingEntries)
    val theoremKey = books.getEntryKey("Citing Theorem")
    val controller = createController(books)
    def replaceInCitingTheorem(newInferenceId: String) =
      controller.replaceInferenceInTheorem(books.bookKey, books.chapterKey, theoremKey, reversalWithExtraPremise.id, newInferenceId).getStatusCode

    "only suggest inferences available to the theorem" in {
      (getSuggestedNames(controller.suggestNewInferencesInTheorem(books.bookKey, books.chapterKey, theoremKey, "reversal")) must contain("Reversal")) and
        (getSuggestedNames(controller.suggestNewInferencesInTheorem(books.bookKey, books.chapterKey, theoremKey, "later")) must beEmpty) and
        (getSuggestedNames(controller.suggestOldInferencesInTheorem(books.bookKey, books.chapterKey, theoremKey, "later")) must beEmpty)
    }
    "be rejected if the new inference is not available to the theorem" in {
      replaceInCitingTheorem(laterInference.id) must beEqualTo(HttpStatus.NOT_FOUND)
    }
    "give a not found response for an unknown theorem" in {
      controller.replaceInferenceInTheorem(books.bookKey, books.chapterKey, "unknown", reversalWithExtraPremise.id, reversal.id).getStatusCode must beEqualTo(HttpStatus.NOT_FOUND)
    }
    "be rejected if the new inference cannot prove the step" in {
      replaceInCitingTheorem(unrelatedInference.id) must beEqualTo(HttpStatus.BAD_REQUEST)
    }
    "rewrite the proof to use the new inference" in {
      val updatedBooks = new Books(citingEntries)
      val response = createController(updatedBooks).replaceInferenceInTheorem(updatedBooks.bookKey, updatedBooks.chapterKey, theoremKey, reversalWithExtraPremise.id, reversal.id)
      val proof = updatedBooks.getEntry("Citing Theorem").entry.asInstanceOf[Theorem].proofs.head
      (response.getStatusCode must beEqualTo(HttpStatus.OK)) and
        (proof.steps.flatMap(GetReferencedInferences(_)).map(_.id) must beEqualTo(Seq(reversal.id)))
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
