package net.prover.model

import net.prover.{ContextHelper, StepBuilderHelper}
import net.prover.model.TestDefinitions.*
import net.prover.model.expressions.{Statement, Term}
import net.prover.model.proof.{Premise, Step, StepContext, TermRearranger}
import net.prover.proving.structure.definitions.{DeductionDefinition, GeneralizationDefinition}
import net.prover.theorems.RecalculateReferences
import net.prover.theorems.steps.RecursiveStepFinder
import net.prover.util.Direction
import scalaz.Scalaz.*
import org.specs2.execute.Result
import org.specs2.mutable.Specification
import org.specs2.specification.core.Fragments

class TermRearrangerSpec extends Specification with StepBuilderHelper {

  // The ids of the inferences cited by assertions in a step, once per citation
  object GetCitedInferenceIds extends RecursiveStepFinder[List[String]] {
    override def apply(statement: Statement): List[String] = Nil
    override def apply(inference: Inference.Summary): List[String] = List(inference.id)
    override def apply(premise: Premise): List[String] = Nil
    override def apply(substitutions: Substitutions): List[String] = Nil
    override def apply(deductionDefinition: DeductionDefinition): List[String] = Nil
    override def apply(generalizationDefinition: GeneralizationDefinition): List[String] = Nil
    // An elided step's highlighted inference is also cited by one of its substeps
    override def apply(step: Step.ElidedStep): List[String] = apply(step.substeps)
  }

  given availableEntries: AvailableEntries = defaultAvailableEntries
  val e = TermVariablePlaceholder("e", 4)
  val f = TermVariablePlaceholder("f", 5)
  given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(a -> 0, b -> 0, c -> 0, d -> 0, e -> 0, f -> 0))

  "rearranging a statement" should {
    def rearrange(targetStatement: Statement, premises: Seq[Statement])(implicit availableEntries: AvailableEntries, variableDefinitions: VariableDefinitions): Option[Step] = {
      given stepContext: StepContext = createBaseStepContext(premises)
      TermRearranger.rearrange(targetStatement)
        .map(step => recalculateReferences(Seq(step)).head)
    }

    def testRearranging(
      targetStatement: Statement,
      premises: Seq[Statement])(
      implicit availableEntries: AvailableEntries,
      variableDefinitions: VariableDefinitions
    ): Result = {
      val step = rearrange(targetStatement, premises)
      step must beSome(beStepThatMakesValidAndCompleteTheorem(premises, targetStatement))
    }

    "rearrange with associativity and commutativity" in {
      val conclusion = Equals(
        add(add(a, b), add(c, d)),
        add(add(a, c), add(b, d)))
      testRearranging(conclusion, Nil)
    }

    "rearrange using a premise in same order" in {
      val premise = Equals(add(a, b), add(c, d))
      val conclusion = Equals(add(d, c), add(b, a))
      testRearranging(conclusion, Seq(premise))
    }

    "rearrange using a premise in reversed order" in {
      val premise = Equals(add(a, b), add(c, d))
      val conclusion = Equals(add(b, a), add(d, c))
      testRearranging(conclusion, Seq(premise))
    }

    "rearrange using a premise inside an equivalence" in {
      val premise = Equals(add(a, b), add(c, d))
      val conclusion = Equivalence(Equals(add(b, a), e), Equals(add(d, c), e))
      testRearranging(conclusion, Seq(premise))
    }

    "rearrange using a reversed premise inside an equivalence" in {
      val premise = Equals(add(a, b), add(c, d))
      val conclusion = Equivalence(Equals(add(d, c), e), Equals(add(b, a), e))
      testRearranging(conclusion, Seq(premise))
    }

    "rearrange inside a function" in {
      val F = TermVariablePlaceholder("F", 4)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(a -> 0, b -> 0, c -> 0, d -> 0, F -> 2))
      val conclusion = Equals(F(add(add(a, b), add(c, d)), add(c, d)), F(add(add(a, c), add(b, d)), add(d, c)))
      testRearranging(conclusion, Nil)
    }

    "rearrange inside equivalence" in {
      val conclusion = Equivalence(Equals(add(add(a, b), add(c, d)), add(c, d)), Equals(add(add(a, c), add(b, d)), add(d, c)))
      testRearranging(conclusion, Nil)
    }

    "rearrange using two operators at once" in {
      // ab + (c + d) = (c + ba) + d
      val conclusion = Equals(add(multiply(a, b), add(c, d)), add(add(c, multiply(b, a)), d))
      testRearranging(conclusion, Nil)
    }

    def testReversableOperationMultipleWays(
      description: String,
      f: (Term, Term) => Term,
      a: Term,
      b: Term,
      result: Term,
      premises: Seq[Statement] = Nil
    ): Unit = {
      // Registered with `in`, as fragments that are only returned aren't added to a mutable specification
      for {
        (interiorDirection, directionDescription) <- Seq((Direction.Forward, "left"), (Direction.Reverse, "right"))
        (sideDirection, sideDescription) <- Seq((Direction.Forward, "LHS"), (Direction.Reverse, "RHS"))
        (sourceWrapper, resultWrapper, wrapperDescription) <- Seq[(Term => Term, Term => Term, String)]((identity[Term], identity[Term], "main"), (add(_, multiply(d, e)), add(multiply(e, d), _), "inner"))
      } {
        s"rearrange using $directionDescription $description on $wrapperDescription $sideDescription" in {
          val source = f.tupled(interiorDirection.swapSourceAndResult(a, b))
          val statement = (Equals.apply(_: Term, _: Term)).tupled(sideDirection.swapSourceAndResult(sourceWrapper(source), resultWrapper(result)))
          testRearranging(statement, premises)
        }
      }
    }

    testReversableOperationMultipleWays("natural distributivity", multiply, a, add(b, c), add(multiply(c, a), multiply(a, b)))
    testReversableOperationMultipleWays("integer distributivity", mulZ, a, addZ(b, c), addZ(mulZ(c, a), mulZ(a, b)), Seq(a, b, c).map(ElementOf(_, Integers)))
    testReversableOperationMultipleWays("integer distributivity on each side", mulZ, a, addZ(mulZ(b, c), mulZ(d, b)), mulZ(b, addZ(mulZ(a, c), mulZ(d, a))), Seq(a, b, c, d).map(ElementOf(_, Integers)))

    "rearrange using multiple distributivities" in {
      // a(bc) + d(ec + f) = (ab + de)c + fd
      testRearranging(Equals(add(multiply(a, multiply(b, c)), multiply(d, add(multiply(e, c), f))), add(multiply(add(multiply(a, b), multiply(d, e)), c), multiply(f, d))), Nil)
    }

    "rearrange using multiple distributivities the other way" in {
      // (f + ce)d + (cb)a = df + c(ba + ed)
      // i.e. the above but backwards
      testRearranging(Equals(add(multiply(add(f, multiply(c, e)), d), multiply(multiply(c, b), a)), add(multiply(d, f), multiply(c, add(multiply(b, a), multiply(e, d))))), Nil)
    }

    testReversableOperationMultipleWays("identity", multiply, One, a, a)
    testReversableOperationMultipleWays("absorber to self", multiply, Zero, a, Zero)
    testReversableOperationMultipleWays("absorber to left absorber", multiply, Zero, a, multiply(Zero, b))
    testReversableOperationMultipleWays("absorber to right absorber", multiply, Zero, a, multiply(b, Zero))

    "rearrange using identities and absorbers" in {
      // (a*1 + b*0, c*1) = (a, c)
      testRearranging(Equals(Pair(add(multiply(a, One), multiply(b, Zero)), multiply(c, One)), Pair(a, c)), Nil)
    }

    testReversableOperationMultipleWays("inverse cancellation to identity", addZ, IntegerNegation(a), a, toZ(Zero), Seq(a).map(ElementOf(_, Integers)))
    testReversableOperationMultipleWays("hidden inverse cancellation", addZ, addZ(a, IntegerNegation(b)), b, a, Seq(a, b).map(ElementOf(_, Integers)))
    testReversableOperationMultipleWays("inverse cancellation on both sides", addZ, IntegerNegation(a), a, addZ(b, IntegerNegation(b)), Seq(a, b).map(ElementOf(_, Integers)))
    testReversableOperationMultipleWays("double inverse cancellation to identity", addZ, addZ(a, IntegerNegation(b)), addZ(IntegerNegation(a), b), toZ(Zero), Seq(a, b).map(ElementOf(_, Integers)))
    testReversableOperationMultipleWays("inverse extraction", mulZ, a, IntegerNegation(b), IntegerNegation(mulZ(a, b)), Seq(a, b).map(ElementOf(_, Integers)))
    testReversableOperationMultipleWays("inverse cancellation to identity with extraction", addZ, mulZ(IntegerNegation(b), a), mulZ(a, b), toZ(Zero), Seq(a, b).map(ElementOf(_, Integers)))
    testReversableOperationMultipleWays("hidden inverse cancellation with extraction", addZ, addZ(mulZ(IntegerNegation(b), a), c), mulZ(a, b), c, Seq(a, b, c).map(ElementOf(_, Integers)))
    // ((a + -b) + -c) + b = a + -c - the cancelling pair isn't adjacent
    testReversableOperationMultipleWays("separated inverse cancellation", addZ, addZ(addZ(a, IntegerNegation(b)), IntegerNegation(c)), b, addZ(a, IntegerNegation(c)), Seq(a, b, c).map(ElementOf(_, Integers)))

    testReversableOperationMultipleWays("subtraction cancellation", addZ, subZ(a, b), b, a, Seq(a, b).map(ElementOf(_, Integers)))
    testReversableOperationMultipleWays("nested subtraction cancellation", addZ, subZ(subZ(a, b), c), b, subZ(a, c), Seq(a, b, c).map(ElementOf(_, Integers)))

    "rearrange by unfolding subtraction directly" in {
      testRearranging(Equals(subZ(a, b), addZ(a, IntegerNegation(b))), Seq(a, b).map(ElementOf(_, Integers)))
    }

    "rearrange by unfolding subtraction in each component" in {
      // (a - b, a - c) = (((a - b) - c) + c, ((a - b) - c) + b)
      testRearranging(
        Equals(Pair(subZ(a, b), subZ(a, c)), Pair(addZ(subZ(subZ(a, b), c), c), addZ(subZ(subZ(a, b), c), b))),
        Seq(a, b, c).map(ElementOf(_, Integers)))
    }

    "not unfold subtraction when it isn't needed" in {
      val premises = Seq(a, b, c).map(ElementOf(_, Integers))
      val statement = Equals(addZ(subZ(a, b), c), addZ(c, subZ(a, b)))
      val step = rearrange(statement, premises)
      step must beSome(beStepThatMakesValidAndCompleteTheorem(premises, statement))
      step.get.serializedLines.mkString("\n") must not(contain(integerSubtraction.id))
    }

    def testUnfoldingCount(statement: Statement, expectedNumberOfUnfoldings: Int): Result = {
      val premises = Seq(a, b, c).map(ElementOf(_, Integers))
      val step = rearrange(statement, premises)
      step must beSome(beStepThatMakesValidAndCompleteTheorem(premises, statement))
      GetCitedInferenceIds(step.get).count(_ == integerSubtraction.id) must beEqualTo(expectedNumberOfUnfoldings)
    }

    "only unfold the subtraction that needs unfolding" in {
      // a - b = ((a - b) + -c) + c, keeping a - b whole, rather than a + -b = ((a + -b) + -c) + c
      testUnfoldingCount(Equals(subZ(a, b), addZ(subZ(subZ(a, b), c), c)), 1)
    }

    "unfold every subtraction when they all need unfolding" in {
      // a + -c = ((a + -b) + -c) + b
      testUnfoldingCount(Equals(subZ(a, c), addZ(subZ(subZ(a, b), c), b)), 3)
    }

    "rearrange a product with an inverse extracted from a nested product" in {
      // a × -(b × c) = -((a × b) × c) - the canonical form of the LHS must flatten b × c once the inverse is extracted
      testRearranging(Equals(mulZ(a, IntegerNegation(mulZ(b, c))), IntegerNegation(mulZ(mulZ(a, b), c))), Seq(a, b, c).map(ElementOf(_, Integers)))
    }

    def testRearrangingBothWays(description: String, lhs: Term, rhs: Term, premises: Seq[Statement]): Unit = {
      s"rearrange $description forwards" in { testRearranging(Equals(lhs, rhs), premises) }
      s"rearrange $description backwards" in { testRearranging(Equals(rhs, lhs), premises) }
    }
    val integerPremises = Seq(a, b, c, d, e).map(ElementOf(_, Integers))

    // -(a + b) = -b + -a
    testRearrangingBothWays("a negated sum", IntegerNegation(addZ(a, b)), addZ(IntegerNegation(b), IntegerNegation(a)), integerPremises)
    // a + -(b + c) = -c + (a + -b)
    testRearrangingBothWays("a negated sum inside a sum", addZ(a, IntegerNegation(addZ(b, c))), addZ(IntegerNegation(c), addZ(a, IntegerNegation(b))), integerPremises)
    // --a = a
    testRearrangingBothWays("a double negation", IntegerNegation(IntegerNegation(a)), a, integerPremises)
    // -(a + -b) = b + -a
    testRearrangingBothWays("a negated sum containing a negation", IntegerNegation(addZ(a, IntegerNegation(b))), addZ(b, IntegerNegation(a)), integerPremises)
    // a - c(ad + be) = a(1 - cd) + b(-(ce)), as in Bezout's Lemma
    testRearrangingBothWays(
      "a negated product of a sum",
      subZ(a, mulZ(c, addZ(mulZ(a, d), mulZ(b, e)))),
      addZ(mulZ(a, subZ(toZ(One), mulZ(c, d))), mulZ(b, IntegerNegation(mulZ(c, e)))),
      integerPremises)

    // a = b - cd from b = cd + a, as in Bezout's Lemma, by substituting the premise into the target
    "rearrange by substituting a premise into the RHS" in {
      testRearranging(Equals(a, subZ(b, mulZ(c, d))), integerPremises :+ Equals(b, addZ(mulZ(c, d), a)))
    }
    "rearrange by substituting a premise into the LHS" in {
      testRearranging(Equals(subZ(b, mulZ(c, d)), a), integerPremises :+ Equals(b, addZ(mulZ(c, d), a)))
    }
    "label a reversed premise substituted into a wrapper as the substitution" in {
      // The last step of a = b - cd from b = cd + a reverses the premise and substitutes it into _ - cd
      val premises = integerPremises :+ Equals(b, addZ(mulZ(c, d), a))
      val statement = Equals(a, subZ(b, mulZ(c, d)))
      val step = rearrange(statement, premises)
      step must beSome(beStepThatMakesValidAndCompleteTheorem(premises, statement))
      // Other steps can reverse things too (e.g. a = a + 0 from the identity), so look for the one reversing the premise
      val reversedPremise = Equals(addZ(mulZ(c, d), a), b)
      def elidedStepsReversingPremise(step: Step): Seq[Step.ElidedStep] = step match {
        case elided: Step.ElidedStep =>
          val directlyReversesPremise = elided.substeps.exists {
            case assertion: Step.AssertionStep => assertion.inference.id == reverseEquality.id && assertion.statement == reversedPremise
            case _ => false
          }
          (if (directlyReversesPremise) Seq(elided) else Nil) ++ elided.substeps.flatMap(elidedStepsReversingPremise)
        case withSubsteps: Step.WithSubsteps => withSubsteps.substeps.flatMap(elidedStepsReversingPremise)
        case _ => Nil
      }
      elidedStepsReversingPremise(step.get).map(_.highlightedInference.map(_.id)) must beEqualTo(Seq(Some(substitutionOfEqualsIntoFunction.id)))
    }

    "rearrange by substituting a reversed premise into the RHS" in {
      testRearranging(Equals(a, subZ(b, mulZ(c, d))), integerPremises :+ Equals(addZ(mulZ(c, d), a), b))
    }
    "rearrange by substituting a reversed premise into the LHS" in {
      testRearranging(Equals(subZ(b, mulZ(c, d)), a), integerPremises :+ Equals(addZ(mulZ(c, d), a), b))
    }
    "rearrange by substituting a premise inside an equivalence" in {
      // (a = b - cd) ↔ (a = a), so that the premise is substituted inside a wrapper around the terms
      testRearranging(Equivalence(Equals(a, subZ(b, mulZ(c, d))), Equals(a, a)), integerPremises :+ Equals(b, addZ(mulZ(c, d), a)))
    }

    "cancel an inverse pair in the target by the shorter route" in {
      // a = a + 0 = a + (cd + -cd) = (a + cd) + -cd = (cd + a) + -cd, rather than going via 0 + a, which needs a
      // second associativity step to move a back to the right
      val statement = Equals(a, addZ(addZ(mulZ(c, d), a), IntegerNegation(mulZ(c, d))))
      val step = rearrange(statement, integerPremises)
      step must beSome(beStepThatMakesValidAndCompleteTheorem(integerPremises, statement))
      GetCitedInferenceIds(step.get).count(_ == integerAdditionIsAssociative.id) must beEqualTo(1)
    }

    "rearrange using inverse with extraction" in {
      testRearranging(
        Equals(addZ(mulZ(a, b), mulZ(b, IntegerNegation(a))), toZ(Zero)),
        Seq(ElementOf(a, Integers), ElementOf(b, Integers))
      )
    }

    "rearrange using an inner distributivity" in {
      // a(b(c+d)) = a(bc) + (ab)d
      testRearranging(
        Equals(
          mulZ(a, mulZ(b, addZ(c, d))),
          addZ(mulZ(a, mulZ(b, c)), mulZ(mulZ(a, b), d))),
        Seq(a, b, c, d).map(ElementOf(_, Integers)))
    }

    "rearrange using an inner distributivity but backwards" in {
      // a(bc) + (ab)d = a(b(c+d))
      testRearranging(
        Equals(
          addZ(mulZ(a, mulZ(b, c)), mulZ(mulZ(a, b), d)),
          mulZ(a, mulZ(b, addZ(c, d)))),
        Seq(a, b, c, d).map(ElementOf(_, Integers)))
    }

    "rearrange using two distributivities" in {
      // (a+b)(c+d) = (ad + ca) + (d+c)b
      testRearranging(
        Equals(
          mulZ(addZ(a, b), addZ(c, d)),
          addZ(addZ(mulZ(a, d), mulZ(c, a)), mulZ(addZ(d, c), b))),
        Seq(a, b, c, d).map(ElementOf(_, Integers)))
    }

    "complex distributivity" in {
      //  (a(cf + de))((bd)(bf)) = (b(df))((ac)(bf) + (bd)(ae))

      // b(a(cf+de)) = (ac)(bf) + (bd)(ae)
      testRearranging(
        Equals(
          mulZ(
            mulZ(a, addZ(mulZ(c, f), mulZ(d, e))),
            mulZ(mulZ(b, d), mulZ(b, f))),
          mulZ(
            mulZ(b, mulZ(d, f)),
            addZ(mulZ(mulZ(a, c), mulZ(b, f)), mulZ(mulZ(b, d), mulZ(a, e))))),
        Seq(a, b, c, d, e, f).map(ElementOf(_, Integers)))
    }
  }

  "rearranging with an operator whose commutativity is a property" should {
    // "Integer Addition Is Commutative" concludes "+ℤ is commutative", and the definition of +ℤ gives "+ℤ is a binary
    // operation on ℤ" - so commutativity can be used via "Definition of Commutative on A", with A fixed as ℤ
    val qualifiedCommutativity = Commutative.qualifiedVersions.head.deconstructionInference

    "prefer the extraction via the qualified definition" in {
      val commutativities = summon[ProvingContext].rearrangeableOperators.map(_.commutativity).filter(_.inference.id == integerAdditionIsCommutative.id)
      commutativities.map(_.inferenceExtraction.extractionDefinition.extractionInferences.head.name) must beEqualTo(Seq(qualifiedCommutativity.name))
    }

    "rearrange using it" in {
      val premises = Seq(ElementOf(a, Integers), ElementOf(b, Integers))
      val target = Equals(addZ(a, b), addZ(b, a))
      given stepContext: StepContext = createBaseStepContext(premises)
      val step = TermRearranger.rearrange(target).map(step => recalculateReferences(Seq(step)).head)

      (step must beSome(beStepThatMakesValidAndCompleteTheorem(premises, target))) and
        (step.toSeq.flatMap(s => net.prover.theorems.GetReferencedInferences(s)).map(_.id) must contain(qualifiedCommutativity.id))
    }
  }
}
