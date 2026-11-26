package net.prover.controllers.models

/** A choice of premise match (or none, if the conclusion alone fixes the substitutions) that can be submitted without
  * any user input, because it fully determines the substitutions and leaves no new targets. */
case class AutoSubmitCandidate(premiseMatch: Option[AutoSubmitCandidate.PremiseMatchIndex])

object AutoSubmitCandidate {
  case class PremiseMatchIndex(premiseIndex: Int, matchIndex: Int)
}
