package net.prover.model.entries

import net.prover.model.definitions.StatementDefinition
import net.prover.model.expressions.{Statement, Term, TermVariable}
import net.prover.model.proof.SubstitutionContext
import net.prover.model._

/**
  * A qualifier on a type that fixes the values of one or more of its variables in terms of the main object (see
  * [[TypeQualifierDefinition.determinedTerms]]) - e.g. `on A` for a binary operation fixes A as `baseSet(∘)`. A
  * property definition that mentions one of those terms can be restated in terms of the qualifier's variable instead.
  */
case class DeterminingQualifier(qualifier: TypeQualifierDefinition, equalityDefinition: StatementDefinition) {
  val determinedTerms: Map[Int, Term] = qualifier.determinedTerms(equalityDefinition)
  def variableDefinitions: Seq[SimpleVariableDefinition] = qualifier.qualifier.variableDefinitions

  /**
    * The determined terms, stated for a main object at term variable `mainIndex` rather than `t0` - e.g. `domain(t0)`
    * for `from` becomes `domain(t2)` if the function in question is `t2`.
    */
  def determinedTermsFor(mainIndex: Int): Seq[(Int, Term)] = {
    determinedTerms.toSeq.sortBy(_._1).map { case (index, term) =>
      index -> term.applySubstitutions(Substitutions(Nil, Seq(TermVariable(mainIndex, Nil))))(SubstitutionContext.outsideProof)
        .getOrElse(throw new Exception(s"Could not restate determined term $term for t$mainIndex"))
    }
  }

  /**
    * Replaces every occurrence of each determined term in the statement with the corresponding qualifier variable,
    * where the qualifier's variables start at index `offset`. Returns None if no determined term occurs.
    */
  def replaceDeterminedTermsWithVariables(statement: Statement, offset: Int): Option[Statement] = {
    replaceDeterminedTermsWithVariables(Seq(statement), offset, 0).map(_.head)
  }

  /**
    * Replaces every occurrence of each determined term, for the main object at term variable `mainIndex`, in each of
    * the statements with the corresponding qualifier variable, where the qualifier's variables start at index `offset`.
    * Returns None if no determined term occurs in any of them, or if the replacement isn't exactly reversible. The
    * statements may only use term variables.
    */
  def replaceDeterminedTermsWithVariables(statements: Seq[Statement], offset: Int, mainIndex: Int): Option[Seq[Statement]] = {
    val terms = determinedTermsFor(mainIndex)
    if (!statements.exists(statement => terms.exists { case (_, term) => occursIn(statement, term) })) {
      None
    } else {
      replaceAnyDeterminedTermsWithVariables(statements, offset, mainIndex)
    }
  }

  /**
    * As [[replaceDeterminedTermsWithVariables]], but leaves the statements as they are if no determined term occurs in
    * them, rather than returning None - which it only does if the replacement isn't exactly reversible.
    */
  def replaceAnyDeterminedTermsWithVariables(statements: Seq[Statement], offset: Int, mainIndex: Int): Option[Seq[Statement]] = {
    val terms = determinedTermsFor(mainIndex)
    statements.map { statement =>
      val replaced = terms.filter { case (_, term) => occursIn(statement, term) }.foldLeft(Option(statement)) { case (statementOption, (index, term)) =>
        statementOption.flatMap(_.getPredicateForTerm(term, 0).specify(Seq(TermVariable(offset + index, Nil)), 0, 0))
      }
      // Only valid if substituting the determined terms back recovers the original statement exactly
      replaced.filter(replaceVariablesWithDeterminedTerms(_, offset, mainIndex) == statement)
    }.traverseOption
  }

  private def occursIn(statement: Statement, term: Term): Boolean = statement.getTerms(0, 0).exists(_._1 == term)

  /**
    * Replaces the qualifier's variables, which start at index `offset` in the given statement, with the terms they are
    * determined by for the main object at term variable `mainIndex`.
    */
  def replaceVariablesWithDeterminedTerms(statement: Statement, offset: Int, mainIndex: Int = 0): Statement = {
    val terms = determinedTermsFor(mainIndex).toMap
    val substitutions = Substitutions(
      Nil,
      (0 until offset).map(TermVariable(_, Nil)) ++ variableDefinitions.indices.map(i => terms.getOrElse(i, TermVariable(offset + i, Nil))))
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
