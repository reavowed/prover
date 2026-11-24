package net.prover.theorems

import net.prover.entries.{StepWithContext, StepsWithContext}
import net.prover.model.*
import net.prover.model.proof.{Step, StepProvingContext}

/**
  * The child steps of a step that can be addressed by a step path, in the same order that step references and
  * display steps use. For most steps these are just the substeps, but some steps flatten a richer structure into
  * their children, and can only be rebuilt from changes that preserve that structure.
  */
object StepChildren {
  def apply(stepWithContext: StepWithContext): Option[StepsWithContext] = {
    stepWithContext.step match {
      case step: Step.WithSubsteps =>
        Some(stepWithContext.forSubsteps(step))
      case step: Step.InferenceWithPremiseDerivationsStep =>
        Some(StepsWithContext(
          premiseSteps(step) :+ step.assertionStep,
          stepWithContext.stepContext.forChild(),
          stepWithContext.proofWithContext))
      case _ =>
        None
    }
  }

  def steps(step: Step): Option[Seq[Step]] = {
    step match {
      case step: Step.WithSubsteps =>
        Some(step.substeps)
      case step: Step.InferenceWithPremiseDerivationsStep =>
        Some(premiseSteps(step) :+ step.assertionStep)
      case _ =>
        None
    }
  }

  /**
    * Rebuilds the given step with new children. For a step with premise derivations, only the assertion can be
    * replaced: the premise derivation steps must be unchanged, and the new final step must still be an inference
    * application without premises.
    */
  def replace(step: Step, newChildren: Seq[Step])(implicit stepProvingContext: StepProvingContext): Option[Step] = {
    step match {
      case step: Step.WithSubsteps =>
        Some(step.replaceSubsteps(newChildren))
      case step: Step.InferenceWithPremiseDerivationsStep =>
        newChildren.initAndLastOption.collect {
          case (newPremiseSteps, newAssertion: Step.InferenceApplicationWithoutPremises) if newPremiseSteps == premiseSteps(step) =>
            step.copy(assertionStep = newAssertion)
        }
      case _ =>
        None
    }
  }

  private def premiseSteps(step: Step.InferenceWithPremiseDerivationsStep): Seq[Step] = {
    step.premises.flatMap(_.toProofSteps)
  }
}
