package net.prover.controllers.models

import com.fasterxml.jackson.annotation.JsonIgnoreProperties
import net.prover.entries.TheoremWithContext
import net.prover.model.entries.Theorem
import net.prover.model.proof.Step
import net.prover.theorems.{DisplayStep, GetDisplaySteps}

@JsonIgnoreProperties(Array("theoremWithContext"))
case class TheoremUpdateProps(
  theorem: Theorem,
  theoremWithContext: TheoremWithContext,
  newInferences: Map[String, InferenceSummary],
  stepsWithReferenceChanges: Seq[List[StepWithReferenceChange]])

case class ProofUpdateProps[T <: StepUpdateProps](
  stepUpdates: T,
  newInferences: Map[String, InferenceSummary],
  stepsWithReferenceChanges: Seq[StepWithReferenceChange]
) {
  def withNewStepUpdateProps[S <: StepUpdateProps](newUpdateProps: S): ProofUpdateProps[S] = {
    ProofUpdateProps(newUpdateProps, newInferences, stepsWithReferenceChanges)
  }
  def getStepsWithReferenceChanges: Seq[DisplayStep] = {
    stepsWithReferenceChanges.map {
      case StepWithReferenceChange(step, path) => GetDisplaySteps(step, path)
    }
  }
}

case class StepWithReferenceChange(step: Step, path: Seq[Int])

sealed trait StepUpdateProps
case class StepInsertionProps(path: Seq[Int], newSteps: Seq[Step]) extends StepUpdateProps {
  def updateStepsFrom(multipleStepReplacementProps: MultipleStepReplacementProps): StepInsertionProps = {
    copy(newSteps = multipleStepReplacementProps.newSteps.slice(path.last - multipleStepReplacementProps.startIndex, path.last - multipleStepReplacementProps.startIndex + newSteps.length))
  }
  def getNewSteps: Seq[DisplayStep] = GetDisplaySteps(newSteps, path.init, path.last)
}
case class StepDeletionProps(parentPath: Seq[Int], startIndex: Int, endIndex: Int) extends StepUpdateProps
case class StepReplacementProps(path: Seq[Int], newSteps: Seq[Step]) extends StepUpdateProps {
  def updateStepsFrom(multipleStepReplacementProps: MultipleStepReplacementProps, offset: Int): StepReplacementProps = {
    copy(newSteps = multipleStepReplacementProps.newSteps.slice(path.last + offset - multipleStepReplacementProps.startIndex, path.last + offset - multipleStepReplacementProps.startIndex + newSteps.length))
  }
  def getNewSteps: Seq[DisplayStep] = GetDisplaySteps(newSteps, path.init, path.last)
}
case class MultipleStepReplacementProps(parentPath: Seq[Int], startIndex: Int, endIndex: Int, newSteps: Seq[Step]) extends StepUpdateProps {
  /**
    * Takes this replacement's steps from the final steps in the given props. `offset` is the number of steps inserted
    * before the replacement as part of the same update (e.g. targets added before a chain), which shift it along in the
    * final steps. The start and end indexes stay relative to the steps before that insertion, which is the order the
    * client applies the two changes in.
    */
  def updateStepsFrom(multipleStepReplacementProps: MultipleStepReplacementProps, offset: Int): MultipleStepReplacementProps = {
    copy(newSteps = multipleStepReplacementProps.newSteps.slice(startIndex + offset - multipleStepReplacementProps.startIndex, startIndex + offset - multipleStepReplacementProps.startIndex + newSteps.length))
  }
  def getNewSteps: Seq[DisplayStep] = GetDisplaySteps(newSteps, parentPath, startIndex)
}
case class InsertionAndReplacementProps(insertion: StepInsertionProps, replacement: StepReplacementProps) extends StepUpdateProps
case class InsertionAndMultipleReplacementProps(insertion: StepInsertionProps, replacement: MultipleStepReplacementProps) extends StepUpdateProps
case class InsertionAndDeletionProps(insertion: StepInsertionProps, deletion: StepDeletionProps) extends StepUpdateProps
