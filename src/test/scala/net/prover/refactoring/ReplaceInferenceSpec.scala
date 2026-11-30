package net.prover.refactoring

import net.prover.StepBuilderHelper
import net.prover.exceptions.InferenceReplacementException
import net.prover.model.TestDefinitions.*
import net.prover.model.expressions.Statement
import net.prover.model.proof.{Step, StepContext, SubstitutionContext}
import net.prover.model.entries.Axiom
import net.prover.model.{AvailableEntries, Inference, ProvingContext, VariableDefinitions}
import net.prover.proving.derivation.DerivedStatement
import net.prover.proving.extraction.{AppliedExtraction, AppliedInferenceExtraction}
import net.prover.proving.rewrite.RewritePremise
import net.prover.theorems.GetReferencedInferences
import org.specs2.execute.Result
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

    // Replaces "Element of Cartesian Product from Coordinates", used to prove "d_0 = (d_0_0, d_0_1)" within a derivation
    // that's used to rewrite "d_0 ∈ c". The equality doesn't determine the sets a and b, so they have to be found by
    // matching "d_0 ∈ a × b", which is either a premise or is derived earlier in the derivation.
    def replaceInRewriteDerivation(
      newInference: Axiom,
      isSourceDerived: Boolean,
      createDerivation: (DerivedStatement, Step.AssertionStep) => DerivedStatement,
      additionalPremises: Seq[Statement] = Nil)(
      checkDerivation: DerivedStatement => Result
    ) = {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(a -> 0, b -> 0, c -> 0, d -> 0))
      given availableEntries: AvailableEntries = defaultAvailableEntries.addEntry(newInference)
      val sourceStatement = ElementOf(First(d), Product(a, b))
      val sourcePremise = if (isSourceDerived) ElementOf(d, Product(Product(a, b), c)) else sourceStatement
      val premises = Seq[Statement](sourcePremise, ElementOf(First(d), c)) ++ additionalPremises
      given stepContext: StepContext = createBaseStepContext(premises)

      val initialStep = recalculateReferences(rewriteStep(
        (sc: SubstitutionContext) => {
          val source = if (isSourceDerived)
            composed(assertion(firstCoordinateOfElementOfCartesianProduct, Nil, Seq(d, Product(a, b), c)))(sc)
          else
            knownPremise(sourceStatement)(sc)
          createDerivation(source, assertion(elementOfCartesianProductFromCoordinates, Nil, Seq(First(d), a, b))(sc))
        },
        assertion(substitutionOfEquals, Seq(ElementOf($, c)), Seq(First(d), Pair(First(First(d)), Second(First(d)))))
      )(SubstitutionContext.outsideProof))

      val result = ReplaceInference(
        elementOfCartesianProductFromCoordinates,
        newInference)(
        createStepWithContext(initialStep)
      ).get.asInstanceOf[Step.RewriteStep]
      val RewritePremise.Known(newDerivation) = result.premise: @unchecked

      checkDerivation(newDerivation) and
        (GetReferencedInferences(result) must contain[Inference](newInference.summary)) and
        (GetReferencedInferences(result) must not(contain[Inference](elementOfCartesianProductFromCoordinates.summary))) and
        (result must beStepThatMakesValidAndCompleteTheorem(premises, initialStep.statement))
    }

    val coordinatesOfElement = Equals(a, Pair(First(a), Second(a)))
    val equalityAsExtraction = createInference(
      "Properties of Element of Cartesian Product",
      Seq(ElementOf(a, Product(b, c))),
      Conjunction(coordinatesOfElement, ElementOf(First(a), b)))
    val equalityWithExtraPremise = createInference(
      "Coordinates of Element of Cartesian Product with First Coordinate in Set",
      Seq(ElementOf(a, Product(b, c)), ElementOf(First(a), b)),
      coordinatesOfElement)
    val equalityWithoutPremises = createInference(
      "Coordinates of Anything",
      Nil,
      coordinatesOfElement)

    def createSimplification(source: DerivedStatement, assertion: Step.AssertionStep): DerivedStatement = {
      DerivedStatement.Simplified(source, AppliedInferenceExtraction(assertion, AppliedExtraction.empty))
    }
    def createComposition(source: DerivedStatement, assertion: Step.AssertionStep): DerivedStatement = {
      DerivedStatement.Composed(Seq(source), assertion)
    }

    "replace a simplification of a known premise" in {
      replaceInRewriteDerivation(equalityAsExtraction, isSourceDerived = false, createSimplification) { derivation =>
        derivation must beLike {
          case DerivedStatement.Simplified(DerivedStatement.Known(_), simplification) => simplification.extraction.nonEmpty must beTrue
        }
      }
    }

    "replace a simplification of a derived premise" in {
      replaceInRewriteDerivation(equalityAsExtraction, isSourceDerived = true, createSimplification) { derivation =>
        derivation must beLike {
          case DerivedStatement.Simplified(DerivedStatement.Composed(_, _), simplification) => simplification.extraction.nonEmpty must beTrue
        }
      }
    }

    "replace a simplification with an inference that needs another premise to be derived" in {
      replaceInRewriteDerivation(equalityWithExtraPremise, isSourceDerived = true, createSimplification) { derivation =>
        derivation must beLike {
          case DerivedStatement.Composed(components, _) =>
            components.map(_.statement) must beEqualTo(Seq(ElementOf(First(d), Product(a, b)), ElementOf(First(First(d)), a)))
        }
      }
    }

    "replace a simplification with an inference that needs another known premise" in {
      val firstCoordinateInSet = ElementOf(First(First(d)), a)
      replaceInRewriteDerivation(equalityWithExtraPremise, isSourceDerived = false, createSimplification, Seq(firstCoordinateInSet)) { derivation =>
        derivation must beLike {
          case DerivedStatement.Composed(components, _) =>
            components must beEqualTo(Seq(DerivedStatement.Known(ElementOf(First(d), Product(a, b))), DerivedStatement.Known(firstCoordinateInSet)))
        }
      }
    }

    "replace a simplification with an inference that no longer needs its source" in {
      replaceInRewriteDerivation(equalityWithoutPremises, isSourceDerived = true, createSimplification) { derivation =>
        derivation must beLike { case DerivedStatement.Asserted(_) => ok }
      }
    }

    "replace the final assertion of a derivation with an extraction" in {
      replaceInRewriteDerivation(equalityAsExtraction, isSourceDerived = true, createComposition) { derivation =>
        derivation must beLike { case DerivedStatement.Composed(Seq(_), _: AppliedInferenceExtraction) => ok }
      }
    }

    "replace an assertion in the middle of a derivation with an extraction" in {
      def createDoubleReversal(source: DerivedStatement, assertionStep: Step.AssertionStep): DerivedStatement = {
        val coordinatePair = Pair(First(First(d)), Second(First(d)))
        val sc = SubstitutionContext.outsideProof
        DerivedStatement.Reversed(
          DerivedStatement.Reversed(
            createComposition(source, assertionStep),
            assertion(reverseEquality, Nil, Seq(First(d), coordinatePair))(sc)),
          assertion(reverseEquality, Nil, Seq(coordinatePair, First(d)))(sc))
      }
      // The final reversal restates the composition, so doesn't appear as a step of its own
      replaceInRewriteDerivation(equalityAsExtraction, isSourceDerived = true, createDoubleReversal) { derivation =>
        derivation must beLike {
          case DerivedStatement.Reversed(DerivedStatement.Reversed(DerivedStatement.Composed(Seq(_), _: AppliedInferenceExtraction), _), _) => ok
        }
      }
    }

    "replace the final assertion of a derivation with one that needs another premise to be derived" in {
      replaceInRewriteDerivation(
        equalityWithExtraPremise,
        isSourceDerived = true,
        createComposition
      ) { derivation => derivation.toProofSteps must haveLength(3) }
    }

    "report where an assertion could not be replaced with an extraction" in {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(a -> 0, b -> 0, c -> 0))
      val alternativeSubstitution = createInference(
        "Substitution of Equals with Equality",
        Seq(Equals(a, b), φ(a)),
        Conjunction(φ(b), Equals(a, b)))
      given availableEntries: AvailableEntries = defaultAvailableEntries.addEntry(alternativeSubstitution)
      given stepContext: StepContext = createBaseStepContext(Seq(Equals(b, a), ElementOf(a, c)))

      val initialStep = recalculateReferences(rewriteStep(
        reversed(assertion(reverseEquality, Nil, Seq(b, a))),
        assertion(substitutionOfEquals, Seq(ElementOf($, c)), Seq(a, b))
      )(SubstitutionContext.outsideProof))

      ReplaceInference(substitutionOfEquals, alternativeSubstitution)(createStepWithContext(initialStep)) must
        beAFailedTry[Step].withThrowable[InferenceReplacementException](".*Cannot replace this assertion with an elided step")
    }
  }

}
