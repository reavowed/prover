package net.prover.proving.extraction

import net.prover.model.{Inference, ProvingContext, VariableDefinitions}
import net.prover.model.expressions.Statement
import net.prover.model.proof.StepContext

import scala.util.matching.Regex

sealed trait Extraction {
  def premises: Seq[Statement]
  def conclusion: Statement
  def variableDefinitions: VariableDefinitions
  def extractionDefinition: ExtractionDefinition
  def additionalVariableNames: Seq[String]
}

case class InferenceExtraction(inference: Inference.Summary, extractionDetails: PartiallyAppliedExtraction) extends Extraction {
  def premises: Seq[Statement] = inference.premises ++ extractionDetails.extractionPremises
  def conclusion: Statement = extractionDetails.conclusion
  def variableDefinitions: VariableDefinitions = inference.variableDefinitions.addSimpleTermVariableNames(extractionDetails.variableTracker.additionalVariableNames)
  def extractionDefinition: ExtractionDefinition = extractionDetails.extractionDefinition
  def additionalVariableNames: Seq[String] = extractionDetails.variableTracker.additionalVariableNames
  def derivedSummary: Inference.Summary = Inference.Summary(inference.name, Inference.calculateHash(premises, conclusion), variableDefinitions, premises, conclusion)
}

case class PremiseExtraction(extractionDetails: PartiallyAppliedExtraction, stepContext: StepContext) extends Extraction {
  def premises: Seq[Statement] = extractionDetails.extractionPremises
  def conclusion: Statement = extractionDetails.conclusion
  def variableDefinitions: VariableDefinitions = stepContext.variableDefinitions.addSimpleTermVariableNames(extractionDetails.variableTracker.additionalVariableNames)
  def extractionDefinition: ExtractionDefinition = extractionDetails.extractionDefinition
  def additionalVariableNames: Seq[String] = extractionDetails.variableTracker.additionalVariableNames
}

object Extraction {
  /**
    * Pairs each extraction with whether it's a bare duplicate: one that reaches the same conclusion as an extraction using
    * a qualified deconstruction, so that they look identical when choosing a conclusion - e.g. `a + b = b + a` from
    * "Natural Addition is Commutative", via the bare definition of commutativity (with premises `a ∈ baseSet(+ℕ)`) as
    * well as via "Definition of Commutative on A" (with premises `+ℕ is a binary operation on A`, `a ∈ A`). The chooser
    * hides bare duplicates unless asked to include them, as the qualified version's premises are usually easier to find.
    */
  def markBareDuplicates[T <: Extraction](extractions: Seq[T])(using provingContext: ProvingContext): Seq[(T, Boolean)] = {
    val qualifiedIds = provingContext.qualifiedDeconstructionInferenceIds
    def isQualified(extraction: T): Boolean = extraction.extractionDefinition.extractionInferences.exists(i => qualifiedIds.contains(i.id))
    val qualifiedConclusions = extractions.filter(isQualified).map(displayedConclusion).toSet
    extractions.map(e => e -> (!isQualified(e) && qualifiedConclusions.contains(displayedConclusion(e))))
  }

  /**
    * The conclusion as it's displayed, with its new variables (e.g. from specifying a quantifier) given by name rather
    * than index - as two extractions can number the same variables differently, e.g. if only one of them adds a
    * variable for a qualifier before them.
    */
  private def displayedConclusion(extraction: Extraction): String = {
    val numberOfExistingVariables = extraction.variableDefinitions.terms.length - extraction.additionalVariableNames.length
    "\\bt(\\d+)\\b".r.replaceAllIn(extraction.conclusion.serialized, m => {
      val index = m.group(1).toInt
      val name = if (index >= numberOfExistingVariables) extraction.additionalVariableNames.lift(index - numberOfExistingVariables).map("#" + _) else None
      Regex.quoteReplacement(name.getOrElse(m.matched))
    })
  }
}
