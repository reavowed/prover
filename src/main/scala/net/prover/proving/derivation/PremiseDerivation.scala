package net.prover.proving.derivation

import net.prover.model.proof.Step
import net.prover.model.unwrapping.Unwrapper

case class PremiseDerivation(wrappers: Seq[Unwrapper], wrappedDerivation: DerivedStatement) {
  def toProofSteps: Seq[Step] = wrappers.rewrap(wrappedDerivation.toProofSteps)
  /**
    * The derivation as a single derived statement, if it can be expressed as one. A wrapped derivation needs at least
    * one step inside the wrapping, since a generalization or deduction can't be empty.
    */
  def toDerivedStatement: Option[DerivedStatement] = {
    if (wrappers.isEmpty) Some(wrappedDerivation)
    else if (wrappedDerivation.nonEmpty) Some(DerivedStatement.Wrapped(wrappers, wrappedDerivation))
    else None
  }
}
