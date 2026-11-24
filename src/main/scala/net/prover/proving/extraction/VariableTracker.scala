package net.prover.proving.extraction

import net.prover.model.Inference
import net.prover.model.proof.StepContext

case class VariableTracker(baseVariableNames: Seq[String], additionalVariableNames: Seq[String]) {
  def namesUsedSoFar: Seq[String] = baseVariableNames ++ additionalVariableNames
  def getAndAddUniqueVariableName(baseName: String): (String, Int, VariableTracker) = {
    val newName = if (!namesUsedSoFar.contains(baseName))
      baseName
    else {
      val i = LazyList.from(1).find(i => !namesUsedSoFar.contains(s"${baseName}_$i")).get
      s"${baseName}_$i"
    }
    (newName, baseVariableNames.length + additionalVariableNames.length, VariableTracker(baseVariableNames, additionalVariableNames :+ newName))
  }

  /**
    * Adds a new variable for each of the inference's term variables that isn't among the given ones, named after it -
    * e.g. for the qualifier variable A of "Definition of Left Distributivity on A", which applying the inference to its
    * main premise doesn't fix. Returns, for each such variable in order, its index in the inference and its new index.
    * The extraction calculator and applier both call this, so that they allocate the same variables.
    */
  def addVariablesNotIn(inference: Inference, fixedIndices: Set[Int]): (Seq[(Int, Int)], VariableTracker) = {
    inference.variableDefinitions.terms.indices.filterNot(fixedIndices.contains).foldLeft((Seq.empty[(Int, Int)], this)) { case ((soFar, tracker), index) =>
      val (_, newIndex, newTracker) = tracker.getAndAddUniqueVariableName(inference.variableDefinitions.terms(index).name)
      (soFar :+ (index -> newIndex), newTracker)
    }
  }
}

object VariableTracker {
  def fromInference(inference: Inference): VariableTracker = VariableTracker(inference.variableDefinitions.terms.map(_.name), Nil)
  def fromStepContext(implicit stepContext: StepContext): VariableTracker = VariableTracker(stepContext.variableDefinitions.terms.map(_.name), Nil)
}
