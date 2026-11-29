package net.prover.controllers

import net.prover.model.*
import net.prover.model.TestDefinitions.*
import net.prover.model.entries.{ChapterEntry, Theorem}
import net.prover.model.expressions.{Statement, StatementVariable}
import net.prover.model.proof.{Premise, Step}
import org.springframework.http.{HttpStatus, ResponseEntity}

class TheoremControllerSpec extends ControllerSpec with InMemoryBooks {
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

  private class TheoremBooks(additionalEntries: ChapterEntry*) extends Books(defaultEntries ++ additionalEntries) {
    private val controller = new TheoremController(bookService)

    def getUpdatedLemma: Theorem = getEntry(lemma.name).entry.asInstanceOf[Theorem]
    def updatePremises(premises: Statement*): ResponseEntity[_] = {
      controller.updatePremises(bookKey, chapterKey, getEntryKey(lemma.name), premises.map(_.serialized))
    }
    def updateConclusion(conclusion: Statement): ResponseEntity[_] = {
      controller.updateConclusion(bookKey, chapterKey, getEntryKey(lemma.name), conclusion.serialized)
    }
  }

  private val usageMessage = """Entry "Uses Lemma" depends on "Lemma""""

  "updating a theorem's premises" should {
    "be rejected if it changes the id of a cited theorem" in {
      val books = new TheoremBooks(lemma, citingTheoremWithOtherStatement)
      val response = books.updatePremises(φ)
      response.getStatusCode must beEqualTo(HttpStatus.BAD_REQUEST)
      response.getBody must beEqualTo(usageMessage)
      books.getUpdatedLemma.premises must beEqualTo(lemma.premises)
    }

    "be allowed if the theorem isn't cited" in {
      val books = new TheoremBooks(lemma)
      books.updatePremises(φ).getStatusCode must beEqualTo(HttpStatus.OK)
      books.getUpdatedLemma.premises.map(_.serialized) must beEqualTo(Seq(parsedPhi.serialized))
    }

    "be allowed if it doesn't change the id of a cited theorem" in {
      val books = new TheoremBooks(lemma, citingTheoremWithOtherStatement)
      books.updatePremises(forAllPsi("y"), φ).getStatusCode must beEqualTo(HttpStatus.OK)
      books.getUpdatedLemma.id must beEqualTo(lemma.id)
      books.getUpdatedLemma.premises.map(_.serialized) must beEqualTo(Seq(forAllPsi("y"), parsedPhi).map(_.serialized))
    }

    // Its id then matches its citation of the earlier theorem, which isn't a citation of itself
    "be allowed if only the theorem's own proof cites an earlier theorem with the same statement" in {
      val earlierTheorem = lemma.copy(name = "Earlier Lemma")
      val lemmaCitingEarlierTheorem = citingLemma.copy(name = lemma.name)
      val books = new TheoremBooks(earlierTheorem, lemmaCitingEarlierTheorem)
      books.updatePremises(lemma.premises :+ Conjunction(φ, φ) *).getStatusCode must beEqualTo(HttpStatus.OK)
      books.getUpdatedLemma.premises.length must beEqualTo(3)
    }
  }

  "updating a theorem's conclusion" should {
    // Without any proofs, as a proof of the old conclusion would also be a reason to reject the update
    val unprovedLemma = lemma.copy(proofs = Nil)

    "be rejected if it changes the id of a cited theorem" in {
      val books = new TheoremBooks(unprovedLemma, citingTheoremWithOtherStatement)
      val response = books.updateConclusion(φ)
      response.getStatusCode must beEqualTo(HttpStatus.BAD_REQUEST)
      response.getBody must beEqualTo(usageMessage)
      books.getUpdatedLemma.conclusion must beEqualTo(lemma.conclusion)
    }

    "be allowed if the theorem isn't cited" in {
      val books = new TheoremBooks(unprovedLemma)
      books.updateConclusion(φ).getStatusCode must beEqualTo(HttpStatus.OK)
      books.getUpdatedLemma.conclusion.serialized must beEqualTo(parsedPhi.serialized)
    }

    "be allowed if it doesn't change the id of a cited theorem" in {
      val books = new TheoremBooks(unprovedLemma, citingTheoremWithOtherStatement)
      val newConclusion = Conjunction(φ, forAllPsi("y"))
      books.updateConclusion(newConclusion).getStatusCode must beEqualTo(HttpStatus.OK)
      books.getUpdatedLemma.id must beEqualTo(lemma.id)
      books.getUpdatedLemma.conclusion.serialized must beEqualTo(newConclusion.serialized)
    }
  }
}
