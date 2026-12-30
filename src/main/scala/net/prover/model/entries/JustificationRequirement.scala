package net.prover.model.entries

import net.prover.model.*
import net.prover.model.expressions.{Statement, Term}
import net.prover.model.proof.SubstitutionContext

import scala.util.{Failure, Success, Try}

/** What an inference must prove in order to justify a definition. */
trait JustificationRequirement {
  /** Follows "it must prove that" */
  def description: String
  /** Checks that the entries allow the requirement to be stated at all. */
  def checkCanBeMet(implicit availableEntries: AvailableEntries): Try[Unit]
  def isMetBy(inference: Inference)(implicit availableEntries: AvailableEntries): Boolean
}

/** For a term defined by a property, with the given premises: that a unique term satisfying `predicate` exists. */
case class UniqueExistenceRequirement(premises: Seq[Statement], predicate: Statement) extends JustificationRequirement {
  override def description: String = "a unique term with the defined property exists, with no premises other than the definition's"

  // The uniqueness of the term is stated using equality
  override def checkCanBeMet(implicit availableEntries: AvailableEntries): Try[Unit] = {
    if (availableEntries.equalityDefinitionOption.isDefined)
      Success(())
    else
      Failure(new Exception("Definition by a property is not possible without equality"))
  }

  override def isMetBy(inference: Inference)(implicit availableEntries: AvailableEntries): Boolean = {
    availableEntries.uniquenessDefinitionOption.exists(_.unapply(inference.conclusion).exists(_._2 == predicate)) &&
      inference.premises.forall(premises.contains)
  }
}

/**
  * For a definition in terms of a related object of its parent type: that there is at most one such object. That is, that
  * `first = second` follows from `premises`, which say that each of them is such an object for the same parent. Nothing
  * has to be proved about whether one exists.
  *
  * The inference's variables don't need to match those used here, so the same theorem can justify several definitions.
  */
case class UniquenessRequirement(objectName: String, premises: Seq[Statement], first: Term, second: Term) extends JustificationRequirement {
  override def description: String = s"any two choices of $objectName are equal, with no premises other than those of the definition's parent type and qualifier"

  override def checkCanBeMet(implicit availableEntries: AvailableEntries): Try[Unit] = {
    if (availableEntries.equalityDefinitionOption.isDefined)
      Success(())
    else
      Failure(new Exception("Definition in terms of a related object is not possible without equality"))
  }

  override def isMetBy(inference: Inference)(implicit availableEntries: AvailableEntries): Boolean = {
    given SubstitutionContext = SubstitutionContext.outsideProof
    def splitConjunction(statement: Statement): Option[(Statement, Statement)] = {
      availableEntries.conjunctionDefinitionOption.flatMap(_.unapply(statement))
    }
    def getConjuncts(statement: Statement): Seq[Statement] = {
      statement +: splitConjunction(statement).toSeq.flatMap { case (left, right) => getConjuncts(left) ++ getConjuncts(right) }
    }
    val knownStatements = premises.flatMap(getConjuncts).distinct
    def isKnown(statement: Statement): Boolean = {
      knownStatements.contains(statement) || splitConjunction(statement).exists { case (left, right) => isKnown(left) && isKnown(right) }
    }
    def matchToKnownStatements(statements: Seq[Statement], substitutions: Substitutions.Possible): Iterator[Substitutions.Possible] = {
      statements match {
        case statement +: otherStatements =>
          val asWhole = knownStatements.iterator
            .flatMap(statement.calculateSubstitutions(_, substitutions))
            .flatMap(matchToKnownStatements(otherStatements, _))
          val byConjuncts = splitConjunction(statement).iterator
            .flatMap { case (left, right) => matchToKnownStatements(left +: right +: otherStatements, substitutions) }
          asWhole ++ byConjuncts
        case _ =>
          Iterator(substitutions)
      }
    }
    availableEntries.equalityDefinitionOption.map(_(first, second)).exists { requiredConclusion =>
      inference.conclusion.calculateSubstitutions(requiredConclusion).iterator
        .flatMap(matchToKnownStatements(inference.premises, _))
        .flatMap(_.confirmTotality(inference.variableDefinitions))
        .exists { substitutions =>
          inference.substituteConclusion(substitutions).contains(requiredConclusion) &&
            inference.substitutePremises(substitutions).exists(_.forall(isKnown))
        }
    }
  }
}
