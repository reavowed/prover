package net.prover.controllers

import net.prover.books.keys.ListWithKeys
import net.prover.books.management.{BookStateManager, QualifiedBookFixtures}
import net.prover.books.model.Book
import net.prover.entries.GlobalContext
import net.prover.model.*
import net.prover.model.TestDefinitions.*
import net.prover.model.entries.{ChapterEntry, Theorem}
import net.prover.model.expressions.{Statement, StatementVariable}
import net.prover.model.proof.{Premise, Step}
import org.mockito.Mockito
import org.mockito.invocation.InvocationOnMock
import org.springframework.http.{HttpStatus, ResponseEntity}

class TheoremControllerSpec extends ControllerSpec with QualifiedBookFixtures {
  given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 0, ψ -> 1), Nil)

  private def forAllPsi(boundVariableName: String): Statement = ForAll(boundVariableName)(ψ($))

  // φ as it is after being parsed, as it's sent to the controller by name
  private val parsedPhi: Statement = StatementVariable(0)

  private val lemma = Theorem(
    "Lemma",
    variableDefinitions,
    Seq(forAllPsi("x"), φ),
    Conjunction(φ, forAllPsi("x")),
    Seq(Theorem.Proof(Seq(Step.TargetStep(Conjunction(φ, forAllPsi("x")))))))
  private val citingLemma = Theorem(
    "Uses Lemma",
    variableDefinitions,
    lemma.premises,
    lemma.conclusion,
    Seq(Theorem.Proof(Seq(Step.AssertionStep(
      lemma.conclusion,
      lemma.summary,
      lemma.premises.map(Premise.Pending),
      Substitutions(Seq(φ, ψ($)), Nil))))))
  // States something else, so that it's only connected to the lemma by its proof
  private val citingTheoremWithOtherStatement = citingLemma.copy(premises = lemma.premises :+ Conjunction(φ, φ))

  /** A controller for in-memory books, using a real book service with only the reading and writing of files mocked. */
  private class Books(additionalEntries: ChapterEntry*) {
    private var globalContext: GlobalContext = context(defaultEntries ++ additionalEntries)
    private val bookStateManager = mock[BookStateManager]
    Mockito.when(bookStateManager.globalContext).thenAnswer((_: InvocationOnMock) => globalContext)
    Mockito.when(bookStateManager.updateBooks[Any](any, org.mockito.ArgumentMatchers.anyBoolean())).thenAnswer { (invocation: InvocationOnMock) =>
      invocation.getArgument[(ListWithKeys[Book] => GlobalContext) => Any](0) { newBooks =>
        globalContext = GlobalContext(newBooks)
        globalContext
      }
    }
    private val controller = new TheoremController(new BookService(using bookStateManager))

    def theorem: Theorem = globalContext.allTheorems.map(_.theorem).find(_.name == lemma.name).get
    private def keys = {
      val theoremWithContext = globalContext.allTheorems.find(_.theorem.name == lemma.name).get
      val chapterWithContext = theoremWithContext.chapterWithContext
      (chapterWithContext.bookWithContext.bookKey, chapterWithContext.chapterKey, theoremWithContext.entryKey)
    }
    def updatePremises(premises: Statement*): ResponseEntity[_] = {
      val (bookKey, chapterKey, theoremKey) = keys
      controller.updatePremises(bookKey, chapterKey, theoremKey, premises.map(_.serialized))
    }
    def updateConclusion(conclusion: Statement): ResponseEntity[_] = {
      val (bookKey, chapterKey, theoremKey) = keys
      controller.updateConclusion(bookKey, chapterKey, theoremKey, conclusion.serialized)
    }
  }

  private val usageMessage = """Entry "Uses Lemma" depends on "Lemma""""

  "updating a theorem's premises" should {
    "be rejected if it changes the id of a cited theorem" in {
      val books = new Books(lemma, citingTheoremWithOtherStatement)
      val response = books.updatePremises(φ)
      response.getStatusCode must beEqualTo(HttpStatus.BAD_REQUEST)
      response.getBody must beEqualTo(usageMessage)
      books.theorem.premises must beEqualTo(lemma.premises)
    }

    "be allowed if the theorem isn't cited" in {
      val books = new Books(lemma)
      books.updatePremises(φ).getStatusCode must beEqualTo(HttpStatus.OK)
      books.theorem.premises.map(_.serialized) must beEqualTo(Seq(parsedPhi.serialized))
    }

    "be allowed if it doesn't change the id of a cited theorem" in {
      val books = new Books(lemma, citingTheoremWithOtherStatement)
      books.updatePremises(forAllPsi("y"), φ).getStatusCode must beEqualTo(HttpStatus.OK)
      books.theorem.id must beEqualTo(lemma.id)
      books.theorem.premises.map(_.serialized) must beEqualTo(Seq(forAllPsi("y"), parsedPhi).map(_.serialized))
    }

    // Its id then matches its citation of the earlier theorem, which isn't a citation of itself
    "be allowed if only the theorem's own proof cites an earlier theorem with the same statement" in {
      val earlierTheorem = lemma.copy(name = "Earlier Lemma")
      val lemmaCitingEarlierTheorem = citingLemma.copy(name = lemma.name)
      val books = new Books(earlierTheorem, lemmaCitingEarlierTheorem)
      books.updatePremises(lemma.premises :+ Conjunction(φ, φ) *).getStatusCode must beEqualTo(HttpStatus.OK)
      books.theorem.premises.length must beEqualTo(3)
    }
  }

  "updating a theorem's conclusion" should {
    // Without any proofs, as a proof of the old conclusion would also be a reason to reject the update
    val unprovedLemma = lemma.copy(proofs = Nil)

    "be rejected if it changes the id of a cited theorem" in {
      val books = new Books(unprovedLemma, citingTheoremWithOtherStatement)
      val response = books.updateConclusion(φ)
      response.getStatusCode must beEqualTo(HttpStatus.BAD_REQUEST)
      response.getBody must beEqualTo(usageMessage)
      books.theorem.conclusion must beEqualTo(lemma.conclusion)
    }

    "be allowed if the theorem isn't cited" in {
      val books = new Books(unprovedLemma)
      books.updateConclusion(φ).getStatusCode must beEqualTo(HttpStatus.OK)
      books.theorem.conclusion.serialized must beEqualTo(parsedPhi.serialized)
    }

    "be allowed if it doesn't change the id of a cited theorem" in {
      val books = new Books(unprovedLemma, citingTheoremWithOtherStatement)
      val newConclusion = Conjunction(φ, forAllPsi("y"))
      books.updateConclusion(newConclusion).getStatusCode must beEqualTo(HttpStatus.OK)
      books.theorem.id must beEqualTo(lemma.id)
      books.theorem.conclusion.serialized must beEqualTo(newConclusion.serialized)
    }
  }
}
