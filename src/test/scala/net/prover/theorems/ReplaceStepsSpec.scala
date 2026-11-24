package net.prover.theorems

import net.prover.StepBuilderHelper
import net.prover.model.*
import net.prover.model.TestDefinitions.*
import net.prover.model.entries.Theorem
import net.prover.model.proof.Step
import net.prover.util.FunctorTypes.*
import org.specs2.mutable.Specification

class ReplaceStepsSpec extends Specification with StepBuilderHelper {
  given availableEntries: AvailableEntries = defaultAvailableEntries
  given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 1, ψ -> 1), Seq(a -> 0))

  "replacing steps inside a step with premise derivations" should {
    // The children are the premise derivation step ("φ(a) ∧ ψ(a)", at 0.0) followed by the assertion (at 0.1).
    val theorem = createTheorem(
      Seq(φ(a), ψ(a)),
      Seq(
        premiseDerivation(
          Seq(combined(assertion(combineConjunction, Seq(φ(a), ψ(a)), Nil))),
          assertion(valueForExistence, Seq(Conjunction(φ($), ψ($))), Seq(a)))))
    val theoremWithContext = createTheoremWithContext(theorem)

    def replaceChildren(f: Seq[Step] => Seq[Step]): Option[Theorem] = {
      ReplaceSteps[WithValue[Unit]#Type](theoremWithContext, 0, Seq(0)) { stepsWithContext =>
        Some((f(stepsWithContext.steps), ()))
      }.map(_._1)
    }

    "find the assertion by its flattened path" in {
      FindStep(theoremWithContext, 0, Seq(0, 1)).map(_.step) must beSome(beAnInstanceOf[Step.AssertionStep])
    }

    "rebuild the step when the assertion is replaced" in {
      val result = replaceChildren { children =>
        val renamedAssertion = children.last.asInstanceOf[Step.AssertionStep]
          .updateStatement(s => scala.util.Try(s.renameBoundVariable("y", 0, Nil).get))
          .get
        children.init :+ renamedAssertion
      }

      result.map(_.proofs.head.steps) must beSome(beLike[Seq[Step]] {
        case Seq(step: Step.InferenceWithPremiseDerivationsStep) =>
          (step.premises must beEqualTo(theorem.proofs.head.steps.head.asInstanceOf[Step.InferenceWithPremiseDerivationsStep].premises)) and
            (step.statement.serialized must startWith("∃ y "))
      })
    }

    "not rebuild the step when the premise derivation steps are changed" in {
      replaceChildren(children => children.tail) must beNone
    }
  }
}
