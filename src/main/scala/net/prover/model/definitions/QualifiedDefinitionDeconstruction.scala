package net.prover.model.definitions

import net.prover.model.expressions.Statement
import net.prover.model.proof.{Premise, SimplificationFinder, Step, StepContext, SubstitutionContext}
import net.prover.model.{Inference, ProvingContext}

/**
  * A deconstruction of a property, stated in terms of a qualifier on its parent type rather than the terms the
  * qualifier's variables are determined by. Applying it needs the qualifier statement as an additional premise, which
  * also supplies the values of the qualifier variables (since they don't appear in the property statement itself).
  */
case class QualifiedDefinitionDeconstruction(
  definition: StatementDefinition,
  inference: Inference.QualifiedStatementDefinition,
  bareQualifierPremise: Statement)
{
  def mainPremise: Statement = inference.premises.head
  /** The qualifier in its usual form, e.g. "∘ is a binary operation on A" */
  def qualifierPremise: Statement = inference.premises(1)

  /**
    * The qualifier variables can be read off either the full qualifier premise or just the qualifier part of it (e.g.
    * "∘ is on A"), so a known statement of either form makes the deconstruction applicable. The step always takes the
    * full qualifier premise, which premise finding can assemble from its parts if necessary.
    */
  def applyToStatement(
    statement: Statement,
    candidateQualifierStatements: Seq[Statement])(
    implicit substitutionContext: SubstitutionContext
  ): Seq[Step.AssertionStep] = {
    for {
      mainSubstitutions <- mainPremise.calculateSubstitutions(statement).toSeq
      candidateStatement <- candidateQualifierStatements
      substitutions <- qualifierPremise.calculateSubstitutions(candidateStatement, mainSubstitutions)
        .orElse(bareQualifierPremise.calculateSubstitutions(candidateStatement, mainSubstitutions))
        .flatMap(_.confirmTotality(inference.variableDefinitions)).toSeq
      qualifierStatement <- qualifierPremise.applySubstitutions(substitutions).toSeq
      conclusion <- inference.conclusion.applySubstitutions(substitutions).toSeq
    } yield Step.AssertionStep(conclusion, inference.summary, Seq(statement, qualifierStatement).map(Premise.Pending), substitutions)
  }.distinct // a statement and its qualifier conjunct give the same step
}

object QualifiedDefinitionDeconstruction {
  /**
    * The statements a qualifier statement may be taken from: inside a proof, the given premises, their structural
    * simplifications, and facts. Outside a proof (i.e. when calculating extractions of an inference) there are none.
    */
  def knownStatements(implicit substitutionContext: SubstitutionContext, provingContext: ProvingContext): Seq[Statement] = {
    substitutionContext match {
      case stepContext: StepContext =>
        val premiseStatements = stepContext.premises.map(_.statement)
        (premiseStatements ++ premiseStatements.flatMap(SimplificationFinder.getSimplifications) ++ provingContext.facts.map(_.statement)).distinct
      case _ =>
        Nil
    }
  }
}
