package net.prover.proving.structure.inferences

import net.prover.model.definitions.{RearrangementStep, Wrapper}
import net.prover.model.expressions.{Expression, Statement, Term}
import net.prover.model.proof.SubstitutionContext
import net.prover.proving.structure.statements.BinaryRelation

case class Equality(relation: BinaryRelation, expansion: Expansion[Term], substitution: Substitution, reversal: Reversal[Term], transitivity: Transitivity[Term]) {
  def apply(left: Term, right: Term)(implicit substitutionContext: SubstitutionContext): Statement = relation(left, right)
  def unapply(statement: Statement)(implicit substitutionContext: SubstitutionContext): Option[(Term, Term)] = relation.unapply(statement)

  def reversalRearrangementStep[T <: Expression](left: Term, right: Term, wrapper: Wrapper[Term, T], expansion: Expansion[T])(implicit substitutionContext: SubstitutionContext): RearrangementStep[T] = {
    val expansionStepOption = expansion.assertionStepIfNecessary(left, right, wrapper)
    RearrangementStep[T](
      wrapper(right),
      reversal.assertionStep(left, right) +: expansionStepOption.toSeq,
      // Inside a wrapper, the substitution is the main point of the step - the reversal just gets the premise the right
      // way round for it
      if (expansionStepOption.nonEmpty) expansion.inference else reversal.inference)
  }
}
