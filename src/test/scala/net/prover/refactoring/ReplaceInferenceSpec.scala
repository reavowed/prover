package net.prover.refactoring

import net.prover.StepBuilderHelper
import net.prover.model.TestDefinitions.*
import net.prover.model.expressions.Statement
import net.prover.model.proof.{Step, StepContext, SubstitutionContext}
import net.prover.model.entries.Axiom
import net.prover.model.{AvailableEntries, Inference, ProvingContext, VariableDefinitions}
import net.prover.proving.derivation.DerivedStatement
import net.prover.proving.rewrite.RewritePremise
import net.prover.theorems.GetReferencedInferences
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

    // The conclusion of these replacements doesn't determine the subset, so it has to be found by matching the premises
    // of the step's assertion - including "c_0 ∈ a", which is derived within the step
    def replaceInStepWithPremiseDerivation(
      oldInference: Axiom,
      createOldApplication: ProvingContext ?=> SubstitutionContext => Step.InferenceApplicationWithoutPremises
    ) = {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(a -> 0, b -> 0, c -> 0, d -> 0))
      given availableEntries: AvailableEntries = defaultAvailableEntries.addEntry(oldInference)
      val premises = Seq[Statement](Subset(a, d), ElementOf(c, Product(a, b)))
      given stepContext: StepContext = createBaseStepContext(premises)

      val initialStep = recalculateReferences(premiseDerivation(
        sc => Seq(composed(assertion(firstCoordinateOfElementOfCartesianProduct, Nil, Seq(c, a, b)))(sc)),
        createOldApplication
      )(SubstitutionContext.outsideProof))

      val result = ReplaceInference(
        oldInference,
        Subset.deconstructionInference.get)(
        createStepWithContext(initialStep)
      ).get

      (result must beAnInstanceOf[Step.InferenceWithPremiseDerivationsStep]) and
        (result.asInstanceOf[Step.InferenceWithPremiseDerivationsStep].inference must beEqualTo(Subset.deconstructionInference.get.summary)) and
        (result.statement must beEqualTo(ElementOf(First(c), d))) and
        (GetReferencedInferences(result) must not(contain[Inference](oldInference.summary))) and
        (result must beStepThatMakesValidAndCompleteTheorem(premises, initialStep.statement))
    }

    "replace an assertion that has premise derivations" in {
      val elementOfSubset = createInference(
        "Element of Subset Is Element of Set",
        Seq(Subset(a, b), ElementOf(c, a)),
        ElementOf(c, b))
      replaceInStepWithPremiseDerivation(
        elementOfSubset,
        assertion(elementOfSubset, Nil, Seq(a, d, First(c))))
    }

    "replace an inference extraction that has premise derivations" in {
      val elementOfSubsetAndSet = createInference(
        "Element of Subset Is Element of Both Sets",
        Seq(Subset(a, b), ElementOf(c, a)),
        Conjunction(ElementOf(c, b), ElementOf(c, a)))
      replaceInStepWithPremiseDerivation(
        elementOfSubsetAndSet,
        inferenceExtraction(
          assertion(elementOfSubsetAndSet, Nil, Seq(a, d, First(c))),
          sc => Seq(assertion(extractLeftConjunct, Seq(ElementOf(First(c), d), ElementOf(First(c), a)), Nil)(sc))))
    }

    "replace an inference in a rewrite premise that has premise derivations" in {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(a -> 0, b -> 0, c -> 0, d -> 0))

      val elementOfCartesianProductProperties = createInference(
        "Properties of Element of Cartesian Product",
        Seq(ElementOf(a, Product(b, c))),
        Conjunction(Equals(a, Pair(First(a), Second(a))), ElementOf(First(a), b)))
      given availableEntries: AvailableEntries = defaultAvailableEntries.addEntry(elementOfCartesianProductProperties)
      val premises = Seq[Statement](ElementOf(d, Product(Product(a, b), c)), ElementOf(First(d), c))
      given stepContext: StepContext = createBaseStepContext(premises)

      // The equality being rewritten doesn't determine the sets a and b, so they have to be found by matching
      // "d_0 ∈ a × b", which is derived within the rewrite premise
      val coordinatePair = Pair(First(First(d)), Second(First(d)))
      val initialStep = recalculateReferences(rewriteStep(
        (sc: SubstitutionContext) => Seq(composed(assertion(firstCoordinateOfElementOfCartesianProduct, Nil, Seq(d, Product(a, b), c)))(sc)),
        assertion(elementOfCartesianProductFromCoordinates, Nil, Seq(First(d), a, b)),
        assertion(substitutionOfEquals, Seq(ElementOf($, c)), Seq(First(d), coordinatePair))
      )(SubstitutionContext.outsideProof))

      val result = ReplaceInference(
        elementOfCartesianProductFromCoordinates,
        elementOfCartesianProductProperties)(
        createStepWithContext(initialStep)
      ).get.asInstanceOf[Step.RewriteStep]
      val RewritePremise.ByInference(newPremises, extraction) = result.premise: @unchecked

      (extraction.inference must beEqualTo(elementOfCartesianProductProperties.summary)) and
        (newPremises.map(_.statement) must beEqualTo(Seq(ElementOf(First(d), Product(a, b))))) and
        (GetReferencedInferences(result) must not(contain[Inference](elementOfCartesianProductFromCoordinates.summary))) and
        (result must beStepThatMakesValidAndCompleteTheorem(premises, initialStep.statement))
    }
  }

}
