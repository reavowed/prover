package net.prover.proving.extraction

import net.prover.model._
import net.prover.model.expressions._
import net.prover.model.proof._
import net.prover.model.utils.ExpressionUtils
import net.prover.model.utils.ExpressionUtils.TypeStatement
import net.prover.proving.structure.definitions.ConjunctionDefinition
import net.prover.proving.structure.inferences.SpecificationInference
import net.prover.proving.structure.statements.BinaryConnectiveStatement

import scala.annotation.tailrec

object ExtractionCalculator {
  private def getSingleStatementExtractions(
    extractionSoFar: PartiallyAppliedExtraction)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    for {
      singleStatementExtractionInference <- provingContext.singleStatementExtractionInferences
      step <- singleStatementExtractionInference.applyToStatement(extractionSoFar.conclusion)
      newExtraction = extractionSoFar.appendExtractionStep(step)
    } yield newExtraction
  }

  private def getDoubleStatementExtractions(
    extractionSoFar: PartiallyAppliedExtraction)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    for {
      doubleStatementExtractionInference <- provingContext.doubleStatementExtractionInferences
      step <- doubleStatementExtractionInference.applyToStatement(extractionSoFar.conclusion)
      newExtraction = extractionSoFar.appendExtractionStep(step)
    } yield newExtraction
  }

  private def getPredicateExtraction(
    extractionSoFar: PartiallyAppliedExtraction)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Option[PartiallyAppliedExtraction] = {
    for {
      SpecificationInference(inference, extractionPremise, _) <- provingContext.specificationInferenceOption
      predicate <- extractionPremise.calculateSubstitutions(extractionSoFar.conclusion).flatMap(_.statements.get(0)) // missing external depth increase?
      boundVariableName <- extractionSoFar.conclusion.asOptionalInstanceOf[DefinedStatement].flatMap(_.boundVariableNames.single)
      (_, newIndex, newVariableTracker) = extractionSoFar.variableTracker.getAndAddUniqueVariableName(boundVariableName)
      substitutions = Substitutions(Seq(predicate), Seq(TermVariable(newIndex)))
      newConclusion <- inference.conclusion.applySubstitutions(substitutions)
      assertionStep = Step.AssertionStep(newConclusion, inference.summary, Seq(Premise.Pending(extractionSoFar.conclusion)), substitutions)
    } yield extractionSoFar.appendExtractionStep(assertionStep, Some(newVariableTracker))
  }

  private def getDefinitionDeconstructionExtractions(
    extractionSoFar: PartiallyAppliedExtraction)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    for {
      definedStatement <- extractionSoFar.conclusion.asOptionalInstanceOf[DefinedStatement].toSeq
      definition = definedStatement.definition
      if implicitly[AvailableEntries].typeStatementDefinitions.contains(definition)
      inference <- definedStatement.definition.deconstructionInference.toSeq
      premise <- inference.premises.single.toSeq
      substitutions <- premise.calculateSubstitutions(extractionSoFar.conclusion).flatMap(_.confirmTotality(inference.variableDefinitions)).toSeq
      deconstructedStatement <- inference.conclusion.applySubstitutions(substitutions).toSeq
      assertionStep = Step.AssertionStep(deconstructedStatement, inference.summary, Seq(Premise.Pending(extractionSoFar.conclusion)), substitutions)
    } yield extractionSoFar.appendExtractionStep(assertionStep)
  }

  /**
    * Extractions of the parts of a type statement with a qualifier or properties, e.g. "∘ is an associative commutative
    * binary operation on A": the base "∘ is a binary operation on A", and each property. Intermediate parts (e.g.
    * "∘ is an associative binary operation on A") are not extracted - anything that applies to them is applied directly
    * to the whole statement instead (see [[getTypeStatementDeconstructionExtractions]]).
    */
  private def getTypeStatementPartExtractions(
    extractionSoFar: PartiallyAppliedExtraction,
    typeStatement: TypeStatement,
    conjunctionDefinition: ConjunctionDefinition)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    def conjunctStep(statement: Statement, takeLeft: Boolean): Option[Step.AssertionStep] = {
      for {
        (first, second) <- conjunctionDefinition.unapply(statement)
        conjunct = if (takeLeft) first else second
        step <- provingContext.singleStatementExtractionInferences.iterator.flatMap(_.applyToStatement(statement)).find(_.statement == conjunct)
      } yield step
    }
    typeStatement.partExtractions(conjunctionDefinition, conjunctStep).map(_.foldLeft(extractionSoFar)(_.appendExtractionStep(_)))
  }

  /**
    * Deconstructions whose premise is a type statement, applied to the part of a type statement that matches it - e.g.
    * "Definition of Commutative on A" applied to "∘ is an associative commutative binary operation on A", by first
    * rearranging it to "∘ is a commutative binary operation on A".
    */
  private def getTypeStatementDeconstructionExtractions(
    extractionSoFar: PartiallyAppliedExtraction,
    typeStatement: TypeStatement,
    conjunctionDefinition: ConjunctionDefinition)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    for {
      conjunctionIntroduction <- provingContext.conjunctionIntroductionInferenceOption.toSeq
      (inference, premiseTypeStatement) <- provingContext.typeStatementDeconstructions
      target <- typeStatement.matchingPart(premiseTypeStatement, conjunctionDefinition).toSeq
      premise <- inference.premises.single.toSeq
      substitutions <- premise.calculateSubstitutions(target).flatMap(_.confirmTotality(inference.variableDefinitions)).toSeq
      deconstructedStatement <- inference.conclusion.applySubstitutions(substitutions).toSeq
      rearrangementSteps <- typeStatement.rearrangementSteps(target, conjunctionDefinition, conjunctionIntroduction).toSeq
      assertionStep = Step.AssertionStep(deconstructedStatement, inference.summary, Seq(Premise.Pending(target)), substitutions)
    } yield extractionSoFar.appendRearrangement(rearrangementSteps, target).appendExtractionStep(assertionStep)
  }

  /**
    * Deconstructions whose premise is a type statement with a qualifier and a single property or object, applied to that
    * property or object on its own - e.g. "Definition of Commutative on A" applied to "∘ is commutative", giving
    * `∀ a ∈ A' ∀ b ∈ A' ...` with the premise "∘ is a binary operation on A'". See [[LonePartDeconstruction]].
    */
  private def getLonePartDeconstructionExtractions(
    extractionSoFar: PartiallyAppliedExtraction)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    for {
      conjunctionDefinition <- provingContext.availableEntries.conjunctionDefinitionOption.toSeq
      conjunctionIntroduction <- provingContext.conjunctionIntroductionInferenceOption.toSeq
      (inference, premiseTypeStatement) <- provingContext.typeStatementDeconstructions
      deconstruction <- LonePartDeconstruction(extractionSoFar.conclusion, inference, premiseTypeStatement, extractionSoFar.variableTracker, i => Some(TermVariable(i, Nil))).toSeq
      deconstructedStatement <- inference.conclusion.applySubstitutions(deconstruction.substitutions).toSeq
      rearrangementSteps <- ExpressionUtils.conjunctionBuildingSteps(extractionSoFar.conclusion, Seq(deconstruction.additionalPremise), deconstruction.premise, conjunctionDefinition, conjunctionIntroduction).toSeq
      assertionStep = Step.AssertionStep(deconstructedStatement, inference.summary, Seq(Premise.Pending(deconstruction.premise)), deconstruction.substitutions)
    } yield extractionSoFar
      .appendRearrangement(rearrangementSteps, deconstruction.premise, Seq(deconstruction.additionalPremise), Some(deconstruction.variableTracker))
      .appendExtractionStep(assertionStep)
  }

  /**
    * Deconstructions that take the qualifier statements, or the conditions on any parent objects, as separate premises
    * after the main one, e.g.
    * "Definition of Left Distributivity on A" applied to "∘ left-distributes over ∗". The qualifier statements become
    * premises of the extraction, with a new variable for each qualifier variable - e.g. `∀ a, b, c ∈ A' ...`, with the
    * premises "∘ is a binary operation on A'" and "∗ is a binary operation on A'".
    */
  private def getSidePremiseDeconstructionExtractions(
    extractionSoFar: PartiallyAppliedExtraction)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    for {
      inference <- provingContext.sidePremiseDeconstructions
      mainPremise <- inference.premises.headOption.toSeq
      fixedSubstitutions <- mainPremise.calculateSubstitutions(extractionSoFar.conclusion).toSeq
      (newVariables, newVariableTracker) = extractionSoFar.variableTracker.addVariablesNotIn(inference, fixedSubstitutions.terms.keySet)
      newVariableTerms = newVariables.map { case (index, newIndex) => index -> TermVariable(newIndex, Nil) }
      substitutions <- fixedSubstitutions.copy(terms = fixedSubstitutions.terms ++ newVariableTerms).confirmTotality(inference.variableDefinitions).toSeq
      premises <- inference.premises.map(_.applySubstitutions(substitutions)).traverseOption.toSeq
      conclusion <- inference.conclusion.applySubstitutions(substitutions).toSeq
      assertionStep = Step.AssertionStep(conclusion, inference.summary, premises.map(Premise.Pending), substitutions)
    } yield extractionSoFar.appendExtractionStep(assertionStep, Some(newVariableTracker))
  }

  private def getNextSimplificationExtractions(
    extractionSoFar: PartiallyAppliedExtraction)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    // A type statement with a qualifier or properties is split into its parts as a whole, rather than one conjunct at a
    // time
    val compoundTypeStatement = for {
      conjunctionDefinition <- provingContext.availableEntries.conjunctionDefinitionOption
      typeStatement <- ExpressionUtils.getTypeStatement(extractionSoFar.conclusion)(provingContext.availableEntries)
      if typeStatement.isCompound
    } yield (typeStatement, conjunctionDefinition)
    val nextExtractions = compoundTypeStatement match {
      case Some((typeStatement, conjunctionDefinition)) =>
        getTypeStatementPartExtractions(extractionSoFar, typeStatement, conjunctionDefinition) ++
          getTypeStatementDeconstructionExtractions(extractionSoFar, typeStatement, conjunctionDefinition)
      case None =>
        getSingleStatementExtractions(extractionSoFar) ++
          getDoubleStatementExtractions(extractionSoFar) ++
          getPredicateExtraction(extractionSoFar).toSeq ++
          getDefinitionDeconstructionExtractions(extractionSoFar) ++
          getLonePartDeconstructionExtractions(extractionSoFar) ++
          getSidePremiseDeconstructionExtractions(extractionSoFar)
    }
    nextExtractions.filter(e => !e.extractionPremises.contains(e.conclusion)) // Filter out spurious extractions
  }

  private def getSimplificationExtractions(
    sourceStatement: Statement,
    variableTracker: VariableTracker)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    @tailrec
    def getSimplificationExtractions(newExtractions: Seq[PartiallyAppliedExtraction], oldExtractions: Seq[PartiallyAppliedExtraction]): Seq[PartiallyAppliedExtraction] = {
      if (newExtractions.isEmpty)
        oldExtractions
      else
        getSimplificationExtractions(newExtractions.flatMap(getNextSimplificationExtractions), oldExtractions ++ newExtractions)
    }
    val baseExtraction = PartiallyAppliedExtraction.initial(sourceStatement, variableTracker)
    getSimplificationExtractions(Seq(baseExtraction), Nil)
  }

  private def addReversal(
    extractionSoFar: PartiallyAppliedExtraction)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Option[PartiallyAppliedExtraction] = {
    for {
      reversal <- provingContext.reversals.find(_.joiner.unapply(extractionSoFar.conclusion).nonEmpty)
      step <- reversal.statementExtractionInference.applyToStatement(extractionSoFar.conclusion)
      newExtraction = extractionSoFar.appendReversal(step)
    } yield newExtraction
  }

  private def addLeftRewrites(
    extractionSoFar: PartiallyAppliedExtraction)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    for {
      BinaryConnectiveStatement(connective, left, right) <- provingContext.asBinaryConnectiveStatement(extractionSoFar.conclusion).toSeq
      rewrite <- provingContext.chainableRewriteInferences
      transitivity <- rewrite.findValidTransitivity(connective)
      rewriteSubstitutions <- rewrite.right.calculateSubstitutions(left).flatMap(_.confirmTotality(rewrite.inference.variableDefinitions))
      rewrittenLeft <- rewrite.left.applySubstitutions(rewriteSubstitutions)
      assertionStep = Step.AssertionStep(connective(rewrittenLeft, left), rewrite.inference.summary, Nil, rewriteSubstitutions)
      transitivityStep = transitivity.assertionStep(rewrittenLeft, left, right)
    } yield extractionSoFar.appendLeftRewrite(assertionStep, transitivityStep)
  }

  private def addRightRewrites(
    extractionSoFar: PartiallyAppliedExtraction)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    for {
      BinaryConnectiveStatement(connective, left, right) <- provingContext.asBinaryConnectiveStatement(extractionSoFar.conclusion).toSeq
      rewrite <- provingContext.chainableRewriteInferences
      transitivity <- rewrite.findValidTransitivity(connective)
      rewriteSubstitutions <- rewrite.left.calculateSubstitutions(right).flatMap(_.confirmTotality(rewrite.inference.variableDefinitions))
      rewrittenRight <- rewrite.right.applySubstitutions(rewriteSubstitutions)
      assertionStep = Step.AssertionStep(connective(right, rewrittenRight), rewrite.inference.summary, Seq(Premise.Pending(extractionSoFar.conclusion)), rewriteSubstitutions)
      transitivityStep = transitivity.assertionStep(left, right, rewrittenRight)
    } yield extractionSoFar.appendRightRewrite(assertionStep, transitivityStep)
  }

  private def addAll(extractions: Seq[PartiallyAppliedExtraction], getNext: PartiallyAppliedExtraction => IterableOnce[PartiallyAppliedExtraction]): Seq[PartiallyAppliedExtraction] = {
    val newExtractions = extractions.flatMap(getNext)
    extractions ++ newExtractions
  }

  private def getExtractions(
    sourceStatement: Statement,
    variableTracker: VariableTracker,
    getInitial: (Statement, VariableTracker) => Seq[PartiallyAppliedExtraction],
    getNexts: (PartiallyAppliedExtraction => IterableOnce[PartiallyAppliedExtraction])*
  ): Seq[PartiallyAppliedExtraction] = {
    val initial = getInitial(sourceStatement, variableTracker)
    getNexts.foldLeft(initial)(addAll)
  }

  private def getExtractions(
    sourceStatement: Statement,
    variableTracker: VariableTracker)(
    implicit substitutionContext: SubstitutionContext,
    provingContext: ProvingContext
  ): Seq[PartiallyAppliedExtraction] = {
    getExtractions(
      sourceStatement,
      variableTracker,
      getSimplificationExtractions,
      addReversal,
      addLeftRewrites,
      addRightRewrites)
  }

  def getInferenceExtractions(inference: Inference)(implicit provingContext: ProvingContext): Seq[InferenceExtraction] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof
    // Don't extract from a construction inference by immediately deconstructing it again
    val inverseDeconstructionIds = provingContext.availableEntries.statementDefinitions.find(_.constructionInference.contains(inference))
      .flatMap(_.deconstructionInference).map(_.id).toSet ++
      provingContext.inverseDeconstructionIdsByConstructionId.getOrElse(inference.id, Set.empty)
    getExtractions(inference.conclusion, VariableTracker.fromInference(inference))
      .filter(extraction => !inference.premises.contains(extraction.conclusion))
      .filter(extraction => !extraction.getDefinition.extractionInferences.exists(i => inverseDeconstructionIds.contains(i.id)))
      .map(innerExtraction => InferenceExtraction(inference.summary, innerExtraction))
  }

  def getPremiseExtractions(premise: Statement)(implicit stepContext: StepContext, provingContext: ProvingContext): Seq[PremiseExtraction] = {
    getExtractions(premise, VariableTracker.fromStepContext)
      .map(innerExtraction => PremiseExtraction(innerExtraction, stepContext))
  }
}
