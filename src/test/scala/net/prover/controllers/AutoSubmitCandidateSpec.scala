package net.prover.controllers

import net.prover.controllers.models.{AutoSubmitCandidate, PathData, PossibleConclusionWithPremises}
import net.prover.model.{AvailableEntries, VariableDefinitions}
import net.prover.model.TestDefinitions.*
import net.prover.model.expressions.Statement
import net.prover.model.proof.{Step, StepContext, StepReference, SubstitutionContext}
import net.prover.proving.extraction.ExtractionDefinition
import org.springframework.http.ResponseEntity

import scala.util.Success

class AutoSubmitCandidateSpec extends ControllerSpec {
  given availableEntries: AvailableEntries = defaultAvailableEntries
  given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 0, ψ -> 0, χ -> 0, ω -> 0), Nil)

  private def setUpTarget(premises: Seq[Statement], target: Statement)(using service: BookService): Unit = {
    given outerStepContext: StepContext = createBaseStepContext(premises).copy(parentReference = StepReference(outerStepPath))
    service.findStep[Step.TargetStep](bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath)) returns Success(createTargetStepWithContext(target))
  }

  private def getCandidate(controller: StepProvingController): Option[AutoSubmitCandidate] = {
    controller.getAutoSubmitCandidateForCurrentTarget(bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath), modusPonens.id, Array.empty, ExtractionDefinition.Empty.serialized)
      .getBody.asInstanceOf[Option[AutoSubmitCandidate]]
  }

  private def getMatchingPremise(controller: StepProvingController, premiseMatch: AutoSubmitCandidate.PremiseMatchIndex): Statement = {
    val possibleConclusion = controller.getPossiblePremisesForCurrentTarget(bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath), modusPonens.id, Array.empty, ExtractionDefinition.Empty.serialized)
      .getBody.asInstanceOf[Option[PossibleConclusionWithPremises]].get
    possibleConclusion.possiblePremises(premiseMatch.premiseIndex).possibleMatches(premiseMatch.matchIndex).matchingPremise
  }

  "finding an auto-submit candidate" should {
    "choose a premise match that leaves every premise known" in {
      given service: BookService = mock[BookService]
      val controller = new StepProvingController
      setUpTarget(Seq(Implication(φ, χ), φ), χ)

      val candidate = getCandidate(controller)

      candidate must beSome
      val premiseMatch = candidate.get.premiseMatch
      premiseMatch must beSome
      // The indexes must refer to the same match in the premise suggestions the UI is showing
      getMatchingPremise(controller, premiseMatch.get) must beEqualTo(Implication(φ, χ))
    }

    "not choose a premise match that would leave a premise as a new target" in {
      given service: BookService = mock[BookService]
      val controller = new StepProvingController
      setUpTarget(Seq(Implication(φ, χ)), χ)

      getCandidate(controller) must beNone
    }
  }
}
