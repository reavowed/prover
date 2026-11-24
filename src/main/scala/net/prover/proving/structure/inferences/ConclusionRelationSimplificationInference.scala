package net.prover.proving.structure.inferences

import net.prover.model._
import net.prover.model.definitions.{Definitions, DerivedInference, DerivedPremise}
import net.prover.model.expressions.Statement
import net.prover.model.proof.{ProofHelper, StepProvingContext, SubstitutionContext}
import net.prover.model.utils.ExpressionUtils
import net.prover.model.utils.ExpressionUtils.TypeLikeStatement
import net.prover.proving.derivation.DerivedStatement
import net.prover.proving.premiseFinding.DerivationFinder
import net.prover.proving.extraction.{ExtractionApplier, InferenceExtraction}
import net.prover.proving.structure.statements.{BinaryRelation, BinaryRelationStatement}

import scala.Ordering.Implicits._

/**
  * An inference that can be applied in reverse to a binary relation statement, simplifying one or both sides.
  * Used in premise finding to break a target premise down into simpler possibilities.
  */
case class ConclusionRelationSimplificationInference(inferenceExtraction: InferenceExtraction, typePremiseOption: Option[TypeLikeStatement], derivedPremises: Seq[DerivedPremise]) extends DerivedInference {
  /**
    * Returns the possible simplifications of the target - each an optional type statement and a set of binary
    * relations - along with a function that takes derivations of each set of simplified targets (in the same order) to
    * a derivation of the target.
    *
    * If the type statement has qualifier variables that don't appear in the conclusion (e.g. the A in
    * `f is a function from A → B, a ∈ A ⊢ f(a) ∈ B`), they can't be determined from the target, so are instead found
    * by matching the type statement against known statements. There may be several such matches, so each is returned
    * as a separate possibility.
    */
  def getConclusionSimplifications(
    target: Statement)(
    implicit stepProvingContext: StepProvingContext
  ): Iterator[(Seq[Statement], Seq[BinaryRelationStatement], (Seq[DerivedStatement], Seq[DerivedStatement]) => DerivedStatement)] = {
    import stepProvingContext.provingContext
    for {
      conclusionSubstitutions <- conclusion.calculateSubstitutions(target).iterator
      substitutions <- conclusionSubstitutions.confirmTotality(variableDefinitions) match {
        case Some(substitutions) => Iterator(substitutions)
        case None => findSubstitutionsFromKnownTypeStatements(conclusionSubstitutions)
      }
      (extractionApplication, _) <- ExtractionApplier.applyInferenceExtractionWithoutPremises(inferenceExtraction, substitutions).iterator
      if extractionApplication.statement == target
      substitutedTypeStatement <- typePremiseOption.map(_.baseStatement.applySubstitutions(substitutions)).swap.iterator
      (simplifiedTargets, derivePremises) <- derivedPremises.getSubstitutedPremises(substitutions).iterator
      targetRelationStatements <- simplifiedTargets.map(provingContext.asBinaryRelationStatement).traverseOption.iterator
    } yield (
      substitutedTypeStatement.toSeq,
      targetRelationStatements,
      (typeStatementDerivations, simplifiedTargetDerivations) =>
        DerivedStatement.Composed(typeStatementDerivations ++ derivePremises(simplifiedTargetDerivations), extractionApplication))
  }

  private def findSubstitutionsFromKnownTypeStatements(
    conclusionSubstitutions: Substitutions.Possible)(
    implicit stepProvingContext: StepProvingContext
  ): Iterator[Substitutions] = {
    for {
      typePremise <- typePremiseOption.iterator
      fromPremises = DerivationFinder.findDerivedStatementBySubstituting(typePremise.baseStatement, conclusionSubstitutions, stepProvingContext.derivedStatementsFromPremises).iterator.map(_._2)
      // Iterator.++ takes its argument by name, so facts are only searched if no premise matches
      substitutions <- fromPremises ++ ProofHelper.findFactBySubstituting(typePremise.baseStatement, conclusionSubstitutions).iterator.map(_._2)
      totalSubstitutions <- substitutions.confirmTotality(variableDefinitions)
    } yield totalSubstitutions
  }
}

object ConclusionRelationSimplificationInference {
  def getAll(definitions: Definitions): Map[BinaryRelation, Seq[ConclusionRelationSimplificationInference]] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof

    def isValidSimplification(premises: Seq[BinaryRelationStatement], conclusion: BinaryRelationStatement, optionalTypeStatement: Option[TypeLikeStatement]): Boolean = {
      // A simplification where the left-hand sides of the premise break down the left-hand side of the conclusion,
      // and all the right-hand sides are constant.
      // e.g. a ∈ ℕ, b ∈ ℕ -> (a, b)ℤ ∈ ℤ
      // e.g. a ∈ ℤ, b ∈ ℤ/{0} -> (a, b)ℚ ∈ ℚ
      // or a ∈ ℤ, b ∈ ℤ -> a + b ∈ ℤ
      val isLhsBreakdown: Boolean = {
        ExpressionUtils.isCombinationOfTermConstants(conclusion.right) &&
          premises.forall(p => ExpressionUtils.isCombinationOfTermConstants(p.right)) &&
          premises.forall(p => p.left.complexity < conclusion.left.complexity) &&
          ExpressionUtils.getCombinationOfSimpleTermVariables(conclusion.left).exists { termVariables =>
            termVariables.zipStrict(premises).exists(_.forall { case (variableName, premise) => ExpressionUtils.getSimpleTermVariable(premise.left).contains(variableName)})
          }
      }
      // A simplification where the right-hand sides of the premise break down the right-hand side of the conclusion,
      // and all the left-hand sides are the same variable.
      // e.g. a ∈ A, a ∉ B -> a ∈ A/B
      val isRhsBreakdown: Boolean = {
        ExpressionUtils.getSimpleTermVariable(conclusion.left).exists(v => premises.forall(p => ExpressionUtils.getSimpleTermVariable(p.left).contains(v))) &&
          premises.forall(p => p.right.complexity < conclusion.right.complexity) &&
          ExpressionUtils.getCombinationOfSimpleTermVariables(conclusion.right).exists { termVariables =>
            termVariables.zipStrict(premises).exists(_.forall { case (variableName, premise) => ExpressionUtils.getSimpleTermVariable(premise.right).contains(variableName)})
          }
      }
      // A simplification where the last premise is of the form a = b, the conclusion is of the form F(a) = G(b),
      // and the other premises relate a single variable to a constant.
      // e.g. a ∈ ℕ, b ∈ ℕ, a = b -> aℤ = bℤ
      val isDoubleSimplification: Boolean = {
        premises.lastOption.exists { lastPremise =>
          lastPremise.left.complexity < conclusion.left.complexity &&
            lastPremise.right.complexity < conclusion.right.complexity &&
            ExpressionUtils.getSimpleTermVariable(lastPremise.left).exists { lastPremiseLhsVariable =>
              ExpressionUtils.getSimpleTermVariable(lastPremise.right).exists { lastPremiseRhsVariable =>
                ExpressionUtils.getSingleSimpleTermVariable(conclusion.left).contains(lastPremiseLhsVariable) &&
                  ExpressionUtils.getSingleSimpleTermVariable(conclusion.right).contains(lastPremiseRhsVariable) &&
                  premises.init.forall { premise =>
                    ExpressionUtils.getSimpleTermVariable(premise.left).exists(v => v == lastPremiseLhsVariable || v == lastPremiseRhsVariable) &&
                      ExpressionUtils.isTermConstant(premise.right)
                  }
              }
            }
        }
      }
      // A simplification that takes the LHS to a variable, using an auxiliary type definition on the RHS
      // e.g. f is a function, a ∈ domain(f) -> f(a) ∈ range(f)
      val isTypeDefinitionSimplification: Boolean = {
        (for {
          typeStatement <- optionalTypeStatement
          typeVariable <- ExpressionUtils.getSimpleTermVariable(typeStatement.mainTerm)
          singlePremise <- premises.single
          conclusionLhsVariables <- ExpressionUtils.getCombinationOfSimpleTermVariables(conclusion.left)
          otherVariable <- conclusionLhsVariables match {
            case Seq(`typeVariable`, otherVariable) => Some(otherVariable)
            case Seq(otherVariable, `typeVariable`) => Some(otherVariable)
            case _ => None
          }
          if ExpressionUtils.getWrappedSimpleTermVariable(conclusion.right).contains(typeVariable)
          if ExpressionUtils.getWrappedSimpleTermVariable(singlePremise.right).contains(typeVariable)
          if ExpressionUtils.getSimpleTermVariable(singlePremise.left).contains(otherVariable)
        } yield true) getOrElse false
      }
      isLhsBreakdown || isRhsBreakdown || isDoubleSimplification || isTypeDefinitionSimplification
    }

    // A simplification that takes the LHS to a variable, using a type statement whose qualifiers give the sets on the
    // RHS. The qualifier variables need not appear in the conclusion - if they don't, they will be determined by
    // finding a matching known type statement.
    // e.g. f is a function from A → B, a ∈ A -> f(a) ∈ B
    def isTypeQualifierSimplification(premises: Seq[BinaryRelationStatement], conclusion: BinaryRelationStatement, optionalTypeStatement: Option[TypeLikeStatement]): Boolean = {
      (for {
        typeStatement <- optionalTypeStatement
        typeVariable <- ExpressionUtils.getSimpleTermVariable(typeStatement.mainTerm)
        qualifierVariables <- typeStatement.qualifierTerms.map(ExpressionUtils.getSimpleTermVariable).traverseOption
        singlePremise <- premises.single
        otherVariable <- ExpressionUtils.getSimpleTermVariable(singlePremise.left)
        conclusionLhsVariables <- ExpressionUtils.getCombinationOfSimpleTermVariables(conclusion.left)
        if conclusionLhsVariables == Seq(typeVariable, otherVariable) || conclusionLhsVariables == Seq(otherVariable, typeVariable)
        premiseRhsVariable <- ExpressionUtils.getSimpleTermVariable(singlePremise.right)
        conclusionRhsVariable <- ExpressionUtils.getSimpleTermVariable(conclusion.right)
        if qualifierVariables.contains(premiseRhsVariable) && qualifierVariables.contains(conclusionRhsVariable)
      } yield true) getOrElse false
    }

    def breakOffTypeStatement(premises: Seq[Statement]): (Option[TypeLikeStatement], Seq[Statement]) = {
      premises.headAndTailOption
        .flatMap { case (head, tail) => ExpressionUtils.getTypeLikeStatement(head)(definitions.allAvailableEntries).map(t => Some(t) -> tail)}
        .getOrElse(None -> premises)
    }

    (for {
      inferenceExtraction <- definitions.allInferenceExtractions
      conclusion <- definitions.asBinaryRelationStatement(inferenceExtraction.conclusion).toSeq
      if inferenceExtraction.premises.nonEmpty
      (optionalTypeStatement, otherPremises) = breakOffTypeStatement(inferenceExtraction.premises)
      conclusionUsesAllVariables = inferenceExtraction.conclusion.usedVariables.usesAll(inferenceExtraction.variableDefinitions)
      // Variables missing from the conclusion can only be filled in from the type statement
      if conclusionUsesAllVariables || (inferenceExtraction.conclusion +: optionalTypeStatement.map(_.baseStatement).toSeq).usedVariables.usesAll(inferenceExtraction.variableDefinitions)
      premiseDesimplifications <- definitions.getPossiblePremiseDesimplifications(otherPremises)
      premises <- premiseDesimplifications.flatMap(_.getRootPremises).map(definitions.asBinaryRelationStatement).traverseOption.toSeq
      if (conclusionUsesAllVariables && isValidSimplification(premises, conclusion, optionalTypeStatement)) || isTypeQualifierSimplification(premises, conclusion, optionalTypeStatement)
    } yield conclusion.relation -> ConclusionRelationSimplificationInference(inferenceExtraction, optionalTypeStatement, premiseDesimplifications)).toSeqMap
  }
}
