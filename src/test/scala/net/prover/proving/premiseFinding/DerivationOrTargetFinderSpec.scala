package net.prover.proving.premiseFinding

import net.prover.model.*
import net.prover.model.TestDefinitions.{a, b, *}
import net.prover.model.expressions.Statement
import net.prover.model.proof.*
import net.prover.proving.derivation.SimpleDerivationStep.toProofStep
import net.prover.StepBuilderHelper
import net.prover.proving.derivation.DerivedStatement
import org.specs2.mutable.Specification

class DerivationOrTargetFinderSpec extends Specification with StepBuilderHelper {
  val lessThan = TestDefinitions.lessThan _ // prevent clash between this definition and the specs2 matcher of the same name
  given availableEntries: AvailableEntries = defaultAvailableEntries
  given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 0, ψ -> 0), Seq(a -> 0, b -> 0, c -> 0, d -> 0))

  "premise finder" should {

    def findPremiseOrTarget(target: Statement, premises: Seq[Statement], depth: Int = 0)(implicit availableEntries: AvailableEntries): (Seq[Step], Seq[Statement]) = {
      given stepContext: StepContext = createBaseStepContext(premises, depth)
      DerivationOrTargetFinder.findDerivationsOrTargets(Seq(target))
        .mapLeft(_.flatMap(_.toProofSteps).distinct)
        .mapRight(_.map(_.statement))
    }

    "only add one half of a conjunction as a target if the other half is present as a premise" in {
      findPremiseOrTarget(
        Conjunction(φ, ψ),
        Seq(φ)
      ) must beEqualTo((
        Seq(assertion(combineConjunction, Seq(φ, ψ), Nil)(SubstitutionContext.outsideProof)),
        Seq(ψ.toVariable)
      ))
    }

    "replace terms in a target using a fact" in {
      val axiom = createInference(
        "Function Properties of Natural Addition",
        Nil,
        Conjunction(
          Function(Addition),
          FunctionFrom(Addition, Product(Naturals, Naturals), Naturals)))

      findPremiseOrTarget(
        ForAllIn("x", Domain(Addition))(ForAllIn("y", Domain(Addition))(φ($.^, $))),
        Nil)(
        defaultAvailableEntriesPlus(axiom)
      ) must beEqualTo((
        Seq(
          inferenceExtraction(
            assertion(axiom, Nil, Nil),
            Seq(
              inferenceExtraction(
                assertion(FunctionFrom.deconstructionInference, Nil, Seq(Addition, Product(Naturals, Naturals), Naturals)),
                Seq(
                  assertion(reverseEquality, Nil, Seq(Domain(Addition), Product(Naturals, Naturals))))))),
          assertion(substitutionOfEquals, Seq(ForAllIn("x", $.^)(ForAllIn("y", $.^^)(φ($.^, $)))), Seq(Product(Naturals, Naturals), Domain(Addition))))(SubstitutionContext.outsideProof),
        Seq(ForAllIn("x", Product(Naturals, Naturals))(ForAllIn("y", Product(Naturals, Naturals))(φ($.^, $)))))
      )
    }

    "deconstruct a non-type-statement target" in {
      findPremiseOrTarget(Conjunction(φ, ψ), Nil) must beEqualTo((
        Seq(assertion(combineConjunction, Seq(φ, ψ), Nil)(SubstitutionContext.outsideProof)),
        Seq(φ.toVariable, ψ.toVariable)
      ))
    }

    "deconstruct a compound conjunction" in {
      findPremiseOrTarget(Conjunction(φ, Conjunction(ψ, χ)), Nil) must beEqualTo(
        Seq(
            assertion(combineConjunction, Seq(ψ, χ), Nil),
            assertion(combineConjunction, Seq(φ, Conjunction(ψ, χ)), Nil)
        )(SubstitutionContext.outsideProof),
        Seq(φ.toVariable, ψ.toVariable, χ.toVariable)
      )
    }

    "not deconstruct a type-statement target" in {
      findPremiseOrTarget(Conjunction(Function(a), FunctionFrom(a, b, c)), Nil) must beEqualTo((Nil, Seq(Conjunction(Function(a), FunctionFrom(a, b, c)))))
    }

    "derive a premise inside generalizations and deductions" in {
      val ∘ = TermVariablePlaceholder("∘", 0)
      val f = TermVariablePlaceholder("f", 1)
      val A = TermVariablePlaceholder("A", 2)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(∘ -> 0, f -> 0, A -> 0))
      val premises = Seq(Conjunction(BinaryOperation(∘), BinaryOperationOn(∘, A)), Conjunction(UnaryOperation(f), UnaryOperationOn(f, A)))
      val target = ForAllIn("a", A)(ForAllIn("b", A)(ElementOf(Apply2(∘, $.^, Apply(f, $)), A)))

      given stepContext: StepContext = createBaseStepContext(premises)
      val (derivations, targets) = DerivationOrTargetFinder.findDerivationsOrTargets(Seq(target))

      (targets must beEmpty) and
        (derivations must beLike { case Seq(DerivedStatement.Wrapped(unwrappers, _)) => unwrappers must haveSize(4) }) and
        (derivations.flatMap(_.toProofSteps) must beStepsThatMakeValidAndCompleteTheorem(premises, target))
    }

    "leave a wrapped premise as a target if its unwrapped statement can't be derived" in {
      val f = TermVariablePlaceholder("f", 0)
      val A = TermVariablePlaceholder("A", 1)
      val B = TermVariablePlaceholder("B", 2)
      val C = TermVariablePlaceholder("C", 3)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(f -> 0, A -> 0, B -> 0, C -> 0))
      val target = ForAllIn("a", A)(ElementOf(Apply(f, $), C))
      findPremiseOrTarget(target, Seq(Conjunction(Function(f), FunctionFrom(f, A, B)))) must beEqualTo((Nil, Seq(target)))
    }
  }
}
