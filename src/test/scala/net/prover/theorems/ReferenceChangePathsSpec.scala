package net.prover.theorems

import net.prover.controllers.models.StepWithReferenceChange
import net.prover.model.AvailableEntries
import net.prover.model.TestDefinitions.*
import net.prover.model.proof.{Premise, Step, StepContext, StepReference, SubstitutionContext}
import net.prover.proving.derivation.DerivedStatement
import net.prover.{StepBuilderHelper, StepHelpers}
import org.specs2.execute.Result
import org.specs2.mutable.Specification

/**
  * The client updates the references of a step by finding it at the reported path in the display steps, so the two must
  * agree, as must the references between them.
  */
class ReferenceChangePathsSpec extends Specification with StepHelpers with StepBuilderHelper {
  given availableEntries: AvailableEntries = defaultAvailableEntries
  given outerStepContext: StepContext = StepContext.withPremisesAndVariables(
    Seq(φ(a), Equals(a, b), ElementOf(a, Product(b, c))),
    getVariableDefinitions(Seq(φ -> 1), Seq(a -> 0, b -> 0, c -> 0)))

  private def getDescendants(step: DisplayStep): Seq[DisplayStep] = {
    val substeps = step match {
      case step: DisplayStep.Deduction => step.substeps
      case step: DisplayStep.Generalization => step.substeps
      case step: DisplayStep.Naming => step.substeps
      case step: DisplayStep.Subproof => step.substeps
      case step: DisplayStep.ElidedInference => step.substeps
      case step: DisplayStep.ElidedWithDescription => step.substeps
      case _: DisplayStep.Target | _: DisplayStep.Assertion => Nil
    }
    step +: substeps.flatMap(getDescendants)
  }

  private def checkReferenceChanges(createStep: SubstitutionContext => Step): Result = {
    val step = createStep(SubstitutionContext.outsideProof)
    val (recalculatedStep, changes) = RecalculateReferences(createStepWithContext(step)).get
    val displaySteps = getDescendants(GetDisplaySteps(recalculatedStep, Seq(0)))
    val displayAssertions = displaySteps.collect { case assertion: DisplayStep.Assertion => assertion }
    val referencedPaths = displayAssertions.flatMap(_.premises).collect { case Premise.Given(_, StepReference(stepPath)) => stepPath }

    changes.map { case StepWithReferenceChange(changedStep, path) => GetDisplaySteps(changedStep, path) } must containTheSameElementsAs(displayAssertions.filter(_.premises.nonEmpty))
    referencedPaths.filterNot(displaySteps.map(_.path).contains) must beEmpty
  }

  "steps with reference changes" should {
    "match the display steps of a rewrite by an inference extraction without premises" in {
      checkReferenceChanges(rewriteStep(
        Nil,
        inferenceExtraction(
          assertion(firstElement, Nil, Seq(a, b)),
          Seq(assertion(reverseEquality, Nil, Seq(First(Pair(a, b)), a)))),
        assertion(substitutionOfEquals, Seq(φ($)), Seq(a, First(Pair(a, b))))))
    }

    "match the display steps of a rewrite by an assertion whose premise is known" in {
      checkReferenceChanges(rewriteStep(
        Seq(knownPremise(ElementOf(a, Product(b, c)))),
        assertion(elementOfCartesianProductFromCoordinates, Nil, Seq(a, b, c)),
        assertion(substitutionOfEquals, Seq(Equals($, b)), Seq(a, Pair(First(a), Second(a))))))
    }

    "match the display steps of a rewrite by an assertion whose premise is derived" in {
      checkReferenceChanges(rewriteStep(
        Seq(reversed(assertion(reverseEquality, Nil, Seq(a, b)))),
        assertion(reverseEquality, Nil, Seq(b, a)),
        assertion(substitutionOfEquals, Seq(ElementOf($, Product(b, c))), Seq(a, b))))
    }

    "match the display steps of a definition deconstruction without additional steps" in {
      checkReferenceChanges(
        inferenceExtraction(
          assertion(IntegerAdditionDefinition.definitionInference, Nil, Nil),
          Seq(inferenceExtraction(
            assertion(BinaryOperationOn.deconstructionInference, Nil, Seq(IntegerAddition, Integers)),
            Nil))))
    }

    "not include a repeated step of a derivation, which isn't displayed" in {
      checkReferenceChanges { sc =>
        val reversedEquality = reversed(assertion(reverseEquality, Nil, Seq(a, b)))(sc)
        val combination = assertion(combineConjunction, Seq(Equals(b, a), Equals(b, a)), Nil)(sc)
        Step.InferenceWithPremiseDerivationsStep(
          Seq(DerivedStatement.Combined(Seq(reversedEquality, reversedEquality), combination)),
          assertion(extractLeftConjunct, Seq(Equals(b, a), Equals(b, a)), Nil)(sc))
      }
    }
  }
}
