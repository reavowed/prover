package net.prover.proving.extraction

import net.prover.model.*
import net.prover.model.expressions.{Statement, Term}
import net.prover.model.proof.SubstitutionContext
import net.prover.model.utils.ExpressionUtils
import net.prover.model.utils.ExpressionUtils.TypeStatement

/**
  * A deconstruction whose premise is a type statement with a qualifier and a single property or object, applied to that
  * property or object on its own - e.g. "Definition of Commutative on A", whose premise is
  * `(∘ is a binary operation ∧ ∘ is on A) ∧ ∘ is commutative`, applied to "∘ is commutative". The rest of the premise,
  * e.g. "∘ is a binary operation on A'", is needed as an additional premise, with a new variable for each qualifier
  * variable that the property or object doesn't fix.
  *
  * @param premise The deconstruction's premise, e.g. `(∘ is a binary operation ∧ ∘ is on A') ∧ ∘ is commutative`.
  * @param additionalPremise The part of the premise other than the property or object, e.g. "∘ is a binary operation on A'".
  * @param substitutions The substitutions for the deconstruction.
  * @param variableTracker The variable tracker, with the new variables added.
  */
case class LonePartDeconstruction(
  premise: Statement,
  additionalPremise: Statement,
  substitutions: Substitutions,
  variableTracker: VariableTracker)

object LonePartDeconstruction {
  /**
    * @param getNewVariableValue The value of each new variable, by its index - a variable itself when calculating
    *                            extractions, or the term it's been given when applying them.
    */
  def apply(
    statement: Statement,
    inference: Inference,
    premiseTypeStatement: TypeStatement,
    variableTracker: VariableTracker,
    getNewVariableValue: Int => Option[Term])(
    using provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Option[LonePartDeconstruction] = {
    for {
      conjunctionDefinition <- provingContext.availableEntries.conjunctionDefinitionOption
      if premiseTypeStatement.explicitQualifier.nonEmpty
      patternPart <- premiseTypeStatement.propertiesAndObjects.single
      part <- ExpressionUtils.getTypePropertyOrObjectStatement(statement)(provingContext.availableEntries)
      if part.definition == patternPart.definition
      fixedSubstitutions <- patternPart.baseStatement.calculateSubstitutions(statement)
      (newVariables, newVariableTracker) = variableTracker.addVariablesNotIn(inference, fixedSubstitutions.terms.keySet)
      newVariableValues <- newVariables.map { case (index, newIndex) => getNewVariableValue(newIndex).map(index -> _) }.traverseOption
      substitutions <- fixedSubstitutions.copy(terms = fixedSubstitutions.terms ++ newVariableValues).confirmTotality(inference.variableDefinitions)
      premise <- inference.premises.single
      substitutedPremise <- premise.applySubstitutions(substitutions)
      (additionalPremise, _) <- conjunctionDefinition.unapply(substitutedPremise)
    } yield LonePartDeconstruction(substitutedPremise, additionalPremise, substitutions, newVariableTracker)
  }
}
