package net.prover.controllers

import net.prover.BookServiceHelper
import net.prover.controllers.models.*
import net.prover.model.TestDefinitions.*
import net.prover.model.entries.Theorem
import net.prover.model.proof.Step
import net.prover.model.{AvailableEntries, VariableDefinitions}
import net.prover.util.FunctorTypes.*
import org.mockito.Mockito
import org.specs2.mutable.Specification

import scala.util.Success

class BookServiceSpec extends Specification with BookServiceHelper {
  given availableEntries: AvailableEntries = defaultAvailableEntries
  given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 0, ψ -> 0, χ -> 0), Nil)

  "replacing a step" should {
    // e.g. proving a target with an inference that adds a premise target before it: the target's conclusion moves
    // down one, so a later step citing it gets a new reference, but only the replacement steps are returned
    "return reference changes for later steps in the same block" in {
      val service = mock[BookService]
      Mockito.when(service.replaceStep[Step.TargetStep](any, any, any, any, any)(any)(using any)).thenCallRealMethod()
      Mockito.when(service.replaceSteps[WithValue[Seq[Step]]#Type](any, any, any, any, any)(any)(using any)).thenCallRealMethod()

      val replacementSteps = Seq(Step.TargetStep(χ), Step.TargetStep(ψ))
      val newSteps = Step.TargetStep(φ) +: replacementSteps :+ Step.TargetStep(Conjunction(φ, ψ))
      val laterStepChange = StepWithReferenceChange(newSteps(3), Seq(3))
      val theorem = createTheorem(Nil, newSteps).copy(proofs = Seq.fill(proofIndex + 1)(Theorem.Proof(newSteps)))
      val referenceChanges = Seq.fill(proofIndex)(Nil) :+ List(laterStepChange)

      service.modifyTheorem[FWithValue[WithValue[Seq[Step]]#Type, MultipleStepReplacementProps]#Type](any, any, any)(any)(using any) returns
        Success((
          (TheoremUpdateProps(theorem, null, Map.empty, referenceChanges), MultipleStepReplacementProps(Nil, 0, 3, newSteps)),
          replacementSteps))

      val result = service.replaceStep[Step.TargetStep](bookKey, chapterKey, theoremKey, proofIndex, Seq(1))(_ => Success(replacementSteps))

      result.map(_.stepUpdates) must beSuccessfulTry(StepReplacementProps(Seq(1), replacementSteps))
      result.map(_.stepsWithReferenceChanges) must beSuccessfulTry(Seq(laterStepChange))
    }
  }
}
