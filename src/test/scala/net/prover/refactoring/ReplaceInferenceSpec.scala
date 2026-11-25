package net.prover.refactoring

import net.prover.StepBuilderHelper
import net.prover.model.TestDefinitions.*
import net.prover.model.expressions.Statement
import net.prover.model.proof.{Step, StepContext, SubstitutionContext}
import net.prover.model.{AvailableEntries, VariableDefinitions}
import net.prover.proving.derivation.DerivedStatement
import net.prover.proving.rewrite.RewritePremise
import org.specs2.mutable.Specification

class ReplaceInferenceSpec extends Specification with StepBuilderHelper {
  "replace inference" should {
    "replace a simple assertion in a rewrite with an extraction" in {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 1), Seq(a -> 0, b -> 0))

      val simpleIntegerAdditionIsCommutative = createInference(
        "Integer Addition is Commutative",
        Seq(ElementOf(a, Integers), ElementOf(b, Integers)),
        Equals(addZ(a, b), addZ(b, a)))
      given availableEntries: AvailableEntries = defaultAvailableEntries.addEntry(simpleIntegerAdditionIsCommutative)
      given stepContext: StepContext = createBaseStepContext(Seq(
        ElementOf(a, Integers),
        ElementOf(b, Integers)))

      val initialStep = recalculateReferences(rewriteStep(
        composed(assertion(simpleIntegerAdditionIsCommutative, Nil, Seq(a, b))),
        assertion(equivalenceOfSubstitutedEquals, Seq(φ($)), Seq(addZ(a, b), addZ(b, a)))
      )(SubstitutionContext.outsideProof))

      val result = ReplaceInference(
        simpleIntegerAdditionIsCommutative,
        integerAdditionIsCommutative)(
        createStepWithContext(initialStep)
      ).get.asInstanceOf[Step.RewriteStep]
      val RewritePremise.ByInference(premises, extraction) = result.premise: @unchecked

      // "Definition of Commutative on A" lets the old premises "a ∈ ℤ" and "b ∈ ℤ" be used directly, with "+ℤ is a
      // binary operation on ℤ" derived from the definition of +ℤ, rather than rewriting them to "a ∈ baseSet(+ℤ)"
      (extraction.inference.id must beEqualTo(integerAdditionIsCommutative.id)) and
        (extraction.extraction.extractionInferences.map(_.id) must contain(Commutative.qualifiedVersions.head.deconstructionInference.id)) and
        (premises.map(_.statement) must contain(allOf[Statement](ElementOf(a, Integers), ElementOf(b, Integers), Conjunction(BinaryOperation(IntegerAddition), BinaryOperationOn(IntegerAddition, Integers))))) and
        (premises.collect { case DerivedStatement.Known(statement) => statement } must beEqualTo(Seq(ElementOf(a, Integers), ElementOf(b, Integers)))) and
        (result must beStepThatMakesValidAndCompleteTheorem(Seq(ElementOf(a, Integers), ElementOf(b, Integers)), initialStep.statement))
    }
  }

}
