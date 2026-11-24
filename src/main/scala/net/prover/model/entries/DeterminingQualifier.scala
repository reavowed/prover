package net.prover.model.entries

import net.prover.model.definitions.StatementDefinition
import net.prover.model.expressions.{Statement, Term, TermVariable}
import net.prover.model.proof.SubstitutionContext
import net.prover.model.{AvailableEntries, SimpleVariableDefinition, Substitutions}

/**
  * A qualifier on a type that fixes the values of one or more of its variables in terms of the main object (see
  * [[TypeQualifierDefinition.determinedTerms]]) - e.g. `on A` for a binary operation fixes A as `baseSet(∘)`. A
  * property definition that mentions one of those terms can be restated in terms of the qualifier's variable instead.
  */
case class DeterminingQualifier(qualifier: TypeQualifierDefinition, equalityDefinition: StatementDefinition) {
  val determinedTerms: Map[Int, Term] = qualifier.determinedTerms(equalityDefinition)
  def variableDefinitions: Seq[SimpleVariableDefinition] = qualifier.qualifier.variableDefinitions

  /**
    * Replaces every occurrence of each determined term in the statement with the corresponding qualifier variable,
    * where the qualifier's variables start at index `offset`. Returns None if no determined term occurs.
    */
  def replaceDeterminedTermsWithVariables(statement: Statement, offset: Int): Option[Statement] = {
    val occurringTerms = determinedTerms.toSeq.sortBy(_._1).filter { case (_, term) => statement.getTerms(0, 0).exists(_._1 == term) }
    if (occurringTerms.isEmpty) {
      None
    } else {
      val replaced = occurringTerms.foldLeft(Option(statement)) { case (statementOption, (index, term)) =>
        statementOption.flatMap(_.getPredicateForTerm(term, 0).specify(Seq(TermVariable(offset + index, Nil)), 0, 0))
      }
      // Only valid if substituting the determined terms back recovers the original statement exactly
      replaced.filter(replaceVariablesWithDeterminedTerms(_, offset) == statement)
    }
  }

  /**
    * Replaces the qualifier's variables, which start at index `offset` in the given statement, with the terms they are
    * determined by.
    */
  def replaceVariablesWithDeterminedTerms(statement: Statement, offset: Int): Statement = {
    val substitutions = Substitutions(
      Nil,
      (0 until offset).map(TermVariable(_, Nil)) ++ variableDefinitions.indices.map(i => determinedTerms.getOrElse(i, TermVariable(offset + i, Nil))))
    statement.applySubstitutions(substitutions)(SubstitutionContext.outsideProof)
      .getOrElse(throw new Exception(s"Could not replace variables of qualifier '${qualifier.symbol}' in $statement"))
  }
}

object DeterminingQualifier {
  /** The qualifiers available on a type that determine at least one of their variables. */
  def forType(parentType: TypeDefinition)(implicit availableEntries: AvailableEntries): Seq[DeterminingQualifier] = {
    for {
      equalityDefinition <- availableEntries.equalityDefinitionOption.toSeq
      qualifier <- availableEntries.qualifiersByType.getOrElse(parentType.symbol, Nil)
      determiningQualifier = DeterminingQualifier(qualifier, equalityDefinition)
      if determiningQualifier.determinedTerms.nonEmpty
    } yield determiningQualifier
  }
}
