package net.prover.controllers

import net.prover.controllers.models.PathData
import net.prover.model.{AvailableEntries, VariableDefinitions}
import net.prover.model.TestDefinitions.*

class ProofControllerSpec extends ControllerSpec {

  val conjunctionAxiom = createInference("Conjunction Axiom", Nil, Conjunction(φ, ψ))

  given availableEntries: AvailableEntries = defaultAvailableEntriesPlus(conjunctionAxiom)
  given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 0, ψ -> 0), Nil)

  "unpacking a step" should {
    "replace an inference extraction with its assertion and extraction steps" in {
      given service: BookService = mock[BookService]
      mockReplaceStepsForSimpleReplacement(service)

      val controller = new ProofController
      controller.unpackStep(bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex) :+
          inferenceExtraction(
            assertion(conjunctionAxiom, Seq(φ, ψ), Nil),
            Seq(assertion(extractLeftConjunct, Seq(φ, ψ), Nil))),
        fillerSteps(stepIndex) :+
          assertion(conjunctionAxiom, Seq(φ, ψ), Nil) :+
          assertion(extractLeftConjunct, Seq(φ, ψ), Nil))
    }

    "replace an elided step with its substeps" in {
      given service: BookService = mock[BookService]
      mockReplaceStepsForSimpleReplacement(service)

      val controller = new ProofController
      controller.unpackStep(bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex) :+
          elided(extractLeftConjunct, Seq(
            assertion(conjunctionAxiom, Seq(φ, ψ), Nil),
            assertion(extractLeftConjunct, Seq(φ, ψ), Nil))),
        fillerSteps(stepIndex) :+
          assertion(conjunctionAxiom, Seq(φ, ψ), Nil) :+
          assertion(extractLeftConjunct, Seq(φ, ψ), Nil))
    }
  }
}
