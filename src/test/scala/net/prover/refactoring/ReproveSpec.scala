package net.prover.refactoring

import net.prover.StepBuilderHelper
import net.prover.model.TestDefinitions.{defaultAvailableEntries, getVariableDefinitions, *}
import net.prover.model.proof.{Step, StepContext, SubstitutionContext}
import net.prover.model.{AvailableEntries, ProvingContext, TermVariablePlaceholder, VariableDefinitions}
import net.prover.proving.extraction.{AppliedExtraction, ExtractionApplier}
import org.specs2.mutable.Specification

class ReproveSpec extends Specification with StepBuilderHelper {
  given availableEntries: AvailableEntries = defaultAvailableEntries

  /**
    * An existing statement extraction with its steps grouped by definition deconstruction, as built when proving (unlike
    * the `existingStatementExtraction` helper, which leaves them ungrouped).
    */
  private def groupedExistingStatementExtraction(steps: SubstitutionContext => Seq[Step.AssertionStep]): SubstitutionContext => Step.ExistingStatementExtractionStep = { sc =>
    given ProvingContext = availableEntriesToProvingContext
    Step.ExistingStatementExtractionStep(Nil, AppliedExtraction(ExtractionApplier.groupStepsByDefinition(steps(sc), endsInReversal = false), Nil, false))
  }

  "reproving" should {
    "replace an existing statement extraction that starts with a deconstruction with an extraction from that deconstruction" in {
      val f = TermVariablePlaceholder("f", 0)
      val A = TermVariablePlaceholder("A", 1)
      val B = TermVariablePlaceholder("B", 2)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(f -> 0, A -> 0, B -> 0))
      given outerStepContext: StepContext = createOuterStepContext(Nil)

      val initialSteps = recalculateReferences(Seq(
        target(Conjunction(Function(f), FunctionFrom(f, A, B))),
        existingStatementExtraction(Seq(
          assertion(FunctionFrom.deconstructionInference, Nil, Seq(f, A, B)),
          assertion(extractRightConjunct, Seq(Function(f), Conjunction(Equals(Domain(f), A), Subset(Range(f), B))), Nil)))
      )(outerStepContext))
      val expectedSteps = recalculateReferences(Seq(
        target(Conjunction(Function(f), FunctionFrom(f, A, B))),
        inferenceExtraction(
          assertion(FunctionFrom.deconstructionInference, Nil, Seq(f, A, B)),
          Seq(
            assertion(extractRightConjunct, Seq(Function(f), Conjunction(Equals(Domain(f), A), Subset(Range(f), B))), Nil)))
      )(outerStepContext))

      Reprove(createStepsWithContext(initialSteps)) must beEqualTo(expectedSteps)
    }

    "replace a grouped existing statement extraction that starts with a deconstruction with an extraction from that deconstruction" in {
      val f = TermVariablePlaceholder("f", 0)
      val A = TermVariablePlaceholder("A", 1)
      val B = TermVariablePlaceholder("B", 2)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(f -> 0, A -> 0, B -> 0))
      given outerStepContext: StepContext = createOuterStepContext(Nil)

      val initialSteps = recalculateReferences(Seq(
        target(Conjunction(Function(f), FunctionFrom(f, A, B))),
        groupedExistingStatementExtraction(Seq(
          assertion(FunctionFrom.deconstructionInference, Nil, Seq(f, A, B)),
          assertion(extractRightConjunct, Seq(Function(f), Conjunction(Equals(Domain(f), A), Subset(Range(f), B))), Nil)))
      )(outerStepContext))
      val expectedSteps = recalculateReferences(Seq(
        target(Conjunction(Function(f), FunctionFrom(f, A, B))),
        inferenceExtraction(
          assertion(FunctionFrom.deconstructionInference, Nil, Seq(f, A, B)),
          Seq(
            assertion(extractRightConjunct, Seq(Function(f), Conjunction(Equals(Domain(f), A), Subset(Range(f), B))), Nil)))
      )(outerStepContext))

      Reprove(createStepsWithContext(initialSteps)) must beEqualTo(expectedSteps)
    }

    "replace an existing statement extraction that starts with a qualified type deconstruction with an extraction from that deconstruction" in {
      val f = TermVariablePlaceholder("f", 0)
      val A = TermVariablePlaceholder("A", 1)
      val B = TermVariablePlaceholder("B", 2)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(f -> 0, A -> 0, B -> 0))
      given outerStepContext: StepContext = createOuterStepContext(Nil)
      val qualifiedFunctionDeconstruction = FunctionFrom.qualifiedTypeDefinition.get.deconstructionInference
      val qualifiedFunctionDefinition = Conjunction(PairSet(f), ForAllIn("a", A)(ExistsUnique("b")(ElementOf(Pair($.^, $), f))))

      val initialSteps = recalculateReferences(Seq(
        target(Conjunction(Function(f), FunctionFrom(f, A, B))),
        groupedExistingStatementExtraction(Seq(
          assertion(qualifiedFunctionDeconstruction, Nil, Seq(f, A, B)),
          assertion(extractLeftConjunct, Seq(qualifiedFunctionDefinition.components(0).asInstanceOf[net.prover.model.expressions.Statement], qualifiedFunctionDefinition.components(1).asInstanceOf[net.prover.model.expressions.Statement]), Nil)))
      )(outerStepContext))
      val expectedSteps = recalculateReferences(Seq(
        target(Conjunction(Function(f), FunctionFrom(f, A, B))),
        inferenceExtraction(
          assertion(qualifiedFunctionDeconstruction, Nil, Seq(f, A, B)),
          Seq(
            assertion(extractLeftConjunct, Seq(qualifiedFunctionDefinition.components(0).asInstanceOf[net.prover.model.expressions.Statement], qualifiedFunctionDefinition.components(1).asInstanceOf[net.prover.model.expressions.Statement]), Nil)))
      )(outerStepContext))

      Reprove(createStepsWithContext(initialSteps)) must beEqualTo(expectedSteps)
    }

    "replace an existing statement extraction that starts with a qualified property deconstruction with an extraction from that deconstruction" in {
      val f = TermVariablePlaceholder("f", 0)
      val A = TermVariablePlaceholder("A", 1)
      val x = TermVariablePlaceholder("x", 2)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(f -> 0, A -> 0, x -> 0))
      given outerStepContext: StepContext = createOuterStepContext(Nil)
      val qualifiedCommutativeDeconstruction = Commutative.qualifiedVersions.head.deconstruction.inference
      val forAllB = ForAllIn("b", A)(Equals(Apply(f, Pair(x, $)), Apply(f, Pair($, x))))

      // Both of the qualified deconstruction's premises are known, so the extraction needs no derived premises
      val initialSteps = recalculateReferences(Seq(
        target(Commutative(f)),
        target(Conjunction(BinaryOperation(f), BinaryOperationOn(f, A))),
        target(ElementOf(x, A)),
        groupedExistingStatementExtraction(Seq(
          assertion(qualifiedCommutativeDeconstruction, Nil, Seq(f, A)),
          assertion(specification, Seq(Implication(ElementOf($, A), ForAllIn("b", A)(Equals(Apply(f, Pair($.^, $)), Apply(f, Pair($, $.^)))))), Seq(x)),
          assertion(modusPonens, Seq(ElementOf(x, A), forAllB), Nil)))
      )(outerStepContext))
      val expectedSteps = recalculateReferences(Seq(
        target(Commutative(f)),
        target(Conjunction(BinaryOperation(f), BinaryOperationOn(f, A))),
        target(ElementOf(x, A)),
        inferenceExtraction(
          assertion(qualifiedCommutativeDeconstruction, Nil, Seq(f, A)),
          Seq(
            assertion(specification, Seq(Implication(ElementOf($, A), ForAllIn("b", A)(Equals(Apply(f, Pair($.^, $)), Apply(f, Pair($, $.^)))))), Seq(x)),
            assertion(modusPonens, Seq(ElementOf(x, A), forAllB), Nil)))
      )(outerStepContext))

      Reprove(createStepsWithContext(initialSteps)) must beEqualTo(expectedSteps)
    }

    "replace an assertion for Substitution of Equals that has a single premise with a rewrite" in {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 1), Seq(a -> 0))
      given outerStepContext: StepContext = createOuterStepContext(Nil)

      val initialSteps = recalculateReferences(Seq(
        target(φ(a)),
        premiseDerivation(
          Seq(assertedStep(assertion(zeroIsLeftIdentityForAddition, Nil, Seq(a)))),
          assertion(substitutionOfEquals, Seq(φ($)), Seq(a, add(Zero, a))))
      )(outerStepContext))
      val expectedSteps = recalculateReferences(Seq(
        target(φ(a)),
        rewriteStep(
          assertedStep(assertion(zeroIsLeftIdentityForAddition, Nil, Seq(a))),
          assertion(substitutionOfEquals, Seq(φ($)), Seq(a, add(Zero, a))))
      )(outerStepContext))

      Reprove(createStepsWithContext(initialSteps)) must beEqualTo(expectedSteps)
    }
  }

}
