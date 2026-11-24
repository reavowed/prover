package net.prover.proving.extraction

import net.prover.controllers.OptionWithResponseExceptionOps
import net.prover.exceptions.BadRequestException
import net.prover.model.*
import net.prover.model.expressions.{DefinedStatement, Statement, Term, TermVariable}
import net.prover.model.proof.Step.InferenceWithPremiseDerivationsStep
import net.prover.model.proof.*
import net.prover.model.unwrapping.Unwrapper
import net.prover.proving.derivation.DefinitionDeconstruction
import net.prover.proving.premiseFinding.DerivationOrTargetFinder
import net.prover.model.utils.ExpressionUtils
import net.prover.model.utils.ExpressionUtils.TypeStatement
import net.prover.proving.structure.inferences.SpecificationInference
import net.prover.proving.structure.statements.BinaryConnectiveStatement

import scala.util.{Failure, Success, Try}

object ExtractionApplier {
  private def applySpecification(
    currentStatement: Statement,
    specificationInference: SpecificationInference,
    variableTracker: VariableTracker,
    innerExtractionDefinition: ExtractionDefinition,
    mainSubstitutions: Substitutions,
    intendedPremises: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Try[PartiallyAppliedExtraction] = {
    for {
      predicate <- specificationInference.premise.calculateSubstitutions(currentStatement)
        .flatMap(_.statements.get(0))
        .orBadRequest(s"Could not get predicate for specification ${specificationInference.inference.id}")
      boundVariableName <- currentStatement.asOptionalInstanceOf[DefinedStatement]
        .flatMap(_.boundVariableNames.single)
        .orBadRequest(s"Statement $currentStatement did not have a single variable")
      (_, newIndex, newVariableTracker) = variableTracker.getAndAddUniqueVariableName(boundVariableName)
      term <- mainSubstitutions.terms.lift(newIndex)
        .orBadRequest(s"Substitutions did not specify a term at index $newIndex")
      extractionSubstitutions = Substitutions(Seq(predicate), Seq(term))
      extractedConclusion <- specificationInference.inference.conclusion.applySubstitutions(extractionSubstitutions)
        .orBadRequest(s"Could not substitute conclusion for specification ${specificationInference.inference.id}")
      innerExtraction <- applyExtraction(extractedConclusion, innerExtractionDefinition, mainSubstitutions, intendedPremises, intendedConclusion, newVariableTracker)
      updatedPredicate <- innerExtraction.mainPremise.calculateApplicatives(Seq(TermVariable(newIndex, Nil)), Substitutions.Possible(Map.empty, Map(0 -> term)))
        .map(_._1)
        .find(_ == predicate)
        .orBadRequest("Could not recalculate applicative")
      updatedSubstitutions = Substitutions(Seq(updatedPredicate), Seq(term))
      updatedMainPremise <- specificationInference.premise.applySubstitutions(updatedSubstitutions)
        .orBadRequest("Could not apply updated substitutions")
      updatedMainPremiseWithVariable = updatedMainPremise.asInstanceOf[DefinedStatement].updateBoundVariableNames(Seq(boundVariableName))
      assertionStep = Step.AssertionStep(innerExtraction.mainPremise, specificationInference.inference.summary, Seq(Premise.Pending(updatedMainPremiseWithVariable)), updatedSubstitutions)
    } yield innerExtraction.prependExtractionStep(assertionStep)
  }

  private def applySimpleExtraction(
    currentStatement: Statement,
    inference: Inference,
    variableTracker: VariableTracker,
    innerExtractionDefinition: ExtractionDefinition,
    updateExtraction: (PartiallyAppliedExtraction, Step.AssertionStep) => PartiallyAppliedExtraction,
    mainSubstitutions: Substitutions,
    intendedPremisesOption: Option[Seq[Statement]],
    intendedConclusion: Option[Statement],
    newVariableValues: Map[Int, Term] = Map.empty)(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Try[PartiallyAppliedExtraction] = {
    // The values of any of the inference's variables that its extraction premise doesn't fix
    val initialSubstitutions = Substitutions.Possible(terms = newVariableValues)
    for {
      (extractionPremise, otherPremises) <- +:.unapply(inference.premises)
        .filter(premises => newVariableValues.nonEmpty || premises._1.usedVariables.usesAll(inference.variableDefinitions))
        .orBadRequest(s"Inference ${inference.id} did not have an extraction premise")
      extractionSubstitutions <- extractionPremise.calculateSubstitutions(currentStatement, initialSubstitutions)
        .flatMap(_.confirmTotality(inference.variableDefinitions))
        .orBadRequest(s"Could not apply extraction premise for inference ${inference.id}")
      extractedConclusion <- inference.conclusion.applySubstitutions(extractionSubstitutions)
        .orBadRequest(s"Could not get extraction conclusion for inference ${inference.id}")
      (intendedPremisesForThisInference, innerIntendedPremises) <- intendedPremisesOption match {
        case Some(intendedPremises) =>
          for {
            (intendedPremises, innerIntendedPremises) <- intendedPremises.takeAndRemainingIfValid(otherPremises.length)
              .orBadRequest("Not enough target statements provided")
          } yield (Some(intendedPremises), Some(innerIntendedPremises))
        case None =>
          Success((None, None))
      }
      innerExtraction <- applyExtraction(extractedConclusion, innerExtractionDefinition, mainSubstitutions, innerIntendedPremises, intendedConclusion, variableTracker)
      updatedSubstitutionsFromIntendedPremises <- intendedPremisesForThisInference match {
        case Some(intendedPremises) =>
          for {
            substitutions <- otherPremises.zip(intendedPremises).foldLeft(Try(initialSubstitutions)) { case (substitutionsSoFarTry, (otherPremise, intendedPremise)) =>
              for {
                substitutionsSoFar <- substitutionsSoFarTry
                newSubstitutions <- otherPremise.calculateSubstitutions(intendedPremise, substitutionsSoFar).orBadRequest(s"Could not calculate substitutions for premise $otherPremise from $intendedPremise")
              } yield newSubstitutions
            }
          } yield substitutions
        case None =>
          Success(initialSubstitutions)
      }
      updatedSubstitutionsFromInnerPremise <- inference.conclusion.calculateSubstitutions(innerExtraction.mainPremise, updatedSubstitutionsFromIntendedPremises).orBadRequest("Could not calculate updated substitutions from inner premise")
      updatedSubstitutions <- extractionPremise.calculateSubstitutions(currentStatement, updatedSubstitutionsFromInnerPremise).flatMap(_.confirmTotality(inference.variableDefinitions)).orBadRequest("Could not calculate updated substitutions from extraction premise")
      updatedMainPremise <- extractionPremise.applySubstitutions(updatedSubstitutions).orBadRequest("Could not apply updated substitutions")
      substitutedPremises <- otherPremises.map(_.applySubstitutions(updatedSubstitutions).orBadRequest(s"Could not apply substitutions to premise")).traverseTry
      assertionStep = Step.AssertionStep(innerExtraction.mainPremise, inference.summary, (updatedMainPremise +: substitutedPremises).map(Premise.Pending), updatedSubstitutions)
    } yield updateExtraction(innerExtraction, assertionStep)
  }

  /**
    * Applies a qualified deconstruction that takes the qualifier statements as separate premises, e.g. "Definition of
    * Left Distributivity on A", to its main premise. Each qualifier variable that the main premise doesn't fix is a new
    * variable, whose value is given by the substitutions.
    */
  private def applySidePremiseDeconstruction(
    currentStatement: Statement,
    inference: Inference,
    variableTracker: VariableTracker,
    innerExtractionDefinition: ExtractionDefinition,
    mainSubstitutions: Substitutions,
    intendedPremisesOption: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Try[PartiallyAppliedExtraction] = {
    for {
      mainPremise <- inference.premises.headOption.orBadRequest(s"Inference ${inference.id} has no premises")
      fixedSubstitutions <- mainPremise.calculateSubstitutions(currentStatement).orBadRequest(s"Could not apply inference ${inference.id} to $currentStatement")
      (newVariables, newVariableTracker) = variableTracker.addVariablesNotIn(inference, fixedSubstitutions.terms.keySet)
      newVariableValues <- newVariables.map { case (index, newIndex) =>
        mainSubstitutions.terms.lift(newIndex).map(index -> _).orBadRequest(s"Substitutions did not specify a term at index $newIndex")
      }.traverseTry
      result <- applySimpleExtraction(
        currentStatement,
        inference,
        newVariableTracker,
        innerExtractionDefinition,
        _.prependExtractionStep(_),
        mainSubstitutions,
        intendedPremisesOption,
        intendedConclusion,
        newVariableValues.toMap)
    } yield result
  }

  /**
    * Applies a deconstruction whose premise is a type statement, e.g. "Definition of Injective from A → B", to the part of
    * the current type statement that it matches, rearranging the statement first if necessary. If the current statement
    * is instead just the premise's property or object, the rest of the premise is an additional premise, with new
    * variables for its qualifier variables (see [[LonePartDeconstruction]]).
    */
  private def applyTypeStatementDeconstruction(
    currentStatement: Statement,
    inference: Inference,
    premiseTypeStatement: TypeStatement,
    variableTracker: VariableTracker,
    innerExtractionDefinition: ExtractionDefinition,
    mainSubstitutions: Substitutions,
    intendedPremisesOption: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Try[PartiallyAppliedExtraction] = {
    val conjunctionDefinitionOption = provingContext.availableEntries.conjunctionDefinitionOption
    val currentTypeStatementOption = ExpressionUtils.getTypeStatement(currentStatement)(provingContext.availableEntries)
    val matchingPartOption = for {
      conjunctionDefinition <- conjunctionDefinitionOption
      currentTypeStatement <- currentTypeStatementOption
      matchingPart <- currentTypeStatement.matchingPart(premiseTypeStatement, conjunctionDefinition)
    } yield matchingPart
    lazy val lonePartDeconstructionOption = LonePartDeconstruction(currentStatement, inference, premiseTypeStatement, variableTracker, mainSubstitutions.terms.lift)
    (matchingPartOption, lonePartDeconstructionOption) match {
      case (None, Some(lonePartDeconstruction)) =>
        applyLonePartDeconstruction(currentStatement, inference, lonePartDeconstruction, innerExtractionDefinition, mainSubstitutions, intendedPremisesOption, intendedConclusion)
      case _ =>
        applyTypeStatementDeconstructionToPart(currentStatement, inference, matchingPartOption.getOrElse(currentStatement), currentTypeStatementOption, variableTracker, innerExtractionDefinition, mainSubstitutions, intendedPremisesOption, intendedConclusion)
    }
  }

  private def applyLonePartDeconstruction(
    currentStatement: Statement,
    inference: Inference,
    lonePartDeconstruction: LonePartDeconstruction,
    innerExtractionDefinition: ExtractionDefinition,
    mainSubstitutions: Substitutions,
    intendedPremisesOption: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Try[PartiallyAppliedExtraction] = {
    for {
      // The additional premise comes first among the extraction's premises
      innerIntendedPremisesOption <- intendedPremisesOption match {
        case Some(intendedPremise +: innerIntendedPremises) if intendedPremise == lonePartDeconstruction.additionalPremise =>
          Success(Some(innerIntendedPremises))
        case Some(intendedPremise +: _) =>
          Failure(BadRequestException(s"Intended premise '$intendedPremise' did not match expected premise '${lonePartDeconstruction.additionalPremise}'"))
        case Some(_) =>
          Failure(BadRequestException("Not enough target statements provided"))
        case None =>
          Success(None)
      }
      innerExtraction <- applySimpleExtraction(lonePartDeconstruction.premise, inference, lonePartDeconstruction.variableTracker, innerExtractionDefinition, _.prependExtractionStep(_), mainSubstitutions, innerIntendedPremisesOption, intendedConclusion)
      conjunctionDefinition <- provingContext.availableEntries.conjunctionDefinitionOption.orBadRequest("No conjunction definition")
      conjunctionIntroduction <- provingContext.conjunctionIntroductionInferenceOption.orBadRequest("No conjunction introduction inference")
      rearrangementSteps <- ExpressionUtils.conjunctionBuildingSteps(currentStatement, Seq(lonePartDeconstruction.additionalPremise), innerExtraction.mainPremise, conjunctionDefinition, conjunctionIntroduction)
        .orBadRequest(s"Could not build ${innerExtraction.mainPremise} from $currentStatement and ${lonePartDeconstruction.additionalPremise}")
    } yield innerExtraction.prependRearrangement(rearrangementSteps, currentStatement, Seq(lonePartDeconstruction.additionalPremise))
  }

  private def applyTypeStatementDeconstructionToPart(
    currentStatement: Statement,
    inference: Inference,
    target: Statement,
    currentTypeStatementOption: Option[TypeStatement],
    variableTracker: VariableTracker,
    innerExtractionDefinition: ExtractionDefinition,
    mainSubstitutions: Substitutions,
    intendedPremisesOption: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Try[PartiallyAppliedExtraction] = {
    val conjunctionDefinitionOption = provingContext.availableEntries.conjunctionDefinitionOption
    for {
      innerExtraction <- applySimpleExtraction(target, inference, variableTracker, innerExtractionDefinition, _.prependExtractionStep(_), mainSubstitutions, intendedPremisesOption, intendedConclusion)
      result <- if (target == currentStatement) {
        Success(innerExtraction)
      } else {
        for {
          currentTypeStatement <- currentTypeStatementOption.orBadRequest(s"Statement $currentStatement is not a type statement")
          conjunctionDefinition <- conjunctionDefinitionOption.orBadRequest("No conjunction definition")
          conjunctionIntroduction <- provingContext.conjunctionIntroductionInferenceOption.orBadRequest("No conjunction introduction inference")
          rearrangementSteps <- currentTypeStatement.rearrangementSteps(innerExtraction.mainPremise, conjunctionDefinition, conjunctionIntroduction)
            .orBadRequest(s"Could not rearrange $currentStatement into ${innerExtraction.mainPremise}")
        } yield innerExtraction.prependRearrangement(rearrangementSteps, currentStatement)
      }
    } yield result
  }

  private def applyLeftRewrite(
    currentStatement: Statement,
    inference: Inference,
    variableTracker: VariableTracker,
    innerExtractionDefinition: ExtractionDefinition,
    mainSubstitutions: Substitutions,
    intendedPremisesOption: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Try[PartiallyAppliedExtraction] = {
    for {
      BinaryConnectiveStatement(connective, left, right) <- provingContext.asBinaryConnectiveStatement(currentStatement)
        .orBadRequest(s"Statement $currentStatement not a connective")
      rewrite <- provingContext.chainableRewriteInferences.find(_.inference == inference)
        .orBadRequest(s"Could not find chainable rewrite with inference ${inference.id}")
      transitivity <- rewrite.findValidTransitivity(connective)
        .orBadRequest("Could not find transitivity")
      rewriteSubstitutions <- rewrite.right.calculateSubstitutions(left)
        .flatMap(_.confirmTotality(rewrite.inference.variableDefinitions))
        .orBadRequest("Could not calculate rewrite substitutions")
      rewrittenLeft <- rewrite.left.applySubstitutions(rewriteSubstitutions)
        .orBadRequest("Could not apply rewrite substitutions")
      rewrittenStatement = connective(rewrittenLeft, right)
      innerExtraction <- applyExtraction(rewrittenStatement, innerExtractionDefinition, mainSubstitutions, intendedPremisesOption, intendedConclusion, variableTracker)
      (updatedRewrittenLeft, updatedRight) <- connective.unapply(innerExtraction.mainPremise)
        .orBadRequest("Inner extraction main premise did not match connective")
      updatedSubstitutions <- rewrite.left.calculateSubstitutions(updatedRewrittenLeft)
        .flatMap(_.confirmTotality(rewrite.inference.variableDefinitions))
        .orBadRequest("Could not calculate updated substitutions from inner premise")
      updatedLeft <- rewrite.right.applySubstitutions(updatedSubstitutions)
        .orBadRequest("Could not apply substitutions to rewrite premise ")
      rewriteStep = Step.AssertionStep(connective(updatedRewrittenLeft, updatedLeft), rewrite.inference.summary, Nil, updatedSubstitutions)
      transitivityStep = transitivity.assertionStep(updatedRewrittenLeft, updatedLeft, updatedRight)
    } yield innerExtraction.prependLeftRewrite(rewriteStep, transitivityStep)
  }

  private def applyRightRewrite(
    currentStatement: Statement,
    inference: Inference,
    variableTracker: VariableTracker,
    innerExtractionDefinition: ExtractionDefinition,
    mainSubstitutions: Substitutions,
    intendedPremisesOption: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Try[PartiallyAppliedExtraction] = {
    for {
      BinaryConnectiveStatement(connective, left, right) <- provingContext.asBinaryConnectiveStatement(currentStatement)
        .orBadRequest(s"Statement $currentStatement not a connective")
      rewrite <- provingContext.chainableRewriteInferences.find(_.inference == inference)
        .orBadRequest(s"Could not find chainable rewrite with inference ${inference.id}")
      transitivity <- rewrite.findValidTransitivity(connective)
        .orBadRequest("Could not find transitivity")
      rewriteSubstitutions <- rewrite.left.calculateSubstitutions(right)
        .flatMap(_.confirmTotality(rewrite.inference.variableDefinitions))
        .orBadRequest("Could not calculate rewrite substitutions")
      rewrittenRight <- rewrite.right.applySubstitutions(rewriteSubstitutions)
        .orBadRequest("Could not apply rewrite substitutions")
      rewrittenStatement = connective(left, rewrittenRight)
      innerExtraction <- applyExtraction(rewrittenStatement, innerExtractionDefinition, mainSubstitutions, intendedPremisesOption, intendedConclusion, variableTracker)
      (updatedLeft, updatedRewrittenRight) <- connective.unapply(innerExtraction.mainPremise)
        .orBadRequest("Inner extraction main premise did not match connective")
      updatedSubstitutions <- rewrite.right.calculateSubstitutions(updatedRewrittenRight)
        .flatMap(_.confirmTotality(rewrite.inference.variableDefinitions))
        .orBadRequest("Could not calculate updated substitutions from inner premise")
      updatedRight <- rewrite.left.applySubstitutions(updatedSubstitutions)
        .orBadRequest("Could not apply substitutions to rewrite premise ")
      rewriteStep = Step.AssertionStep(connective(updatedRight, updatedRewrittenRight), rewrite.inference.summary, Nil, updatedSubstitutions)
      transitivityStep = transitivity.assertionStep(updatedLeft, updatedRight, updatedRewrittenRight)
    } yield innerExtraction.prependRightRewrite(rewriteStep, transitivityStep)
  }

  private def applyExtraction(
    currentStatement: Statement,
    extractionDefinition: ExtractionDefinition,
    substitutions: Substitutions,
    intendedPremises: Option[Seq[Statement]],
    intendedConclusion: Option[Statement],
    variableTracker: VariableTracker)(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Try[PartiallyAppliedExtraction] = {
    extractionDefinition.extractionInferences match {
      case inference +: tailInferences if provingContext.sidePremiseDeconstructionIds.contains(inference.id) =>
        applySidePremiseDeconstruction(
          currentStatement,
          inference,
          variableTracker,
          extractionDefinition.copy(extractionInferences = tailInferences),
          substitutions,
          intendedPremises,
          intendedConclusion)
      case inference +: tailInferences if provingContext.typeStatementDeconstructionsByInferenceId.contains(inference.id) =>
        applyTypeStatementDeconstruction(
          currentStatement,
          inference,
          provingContext.typeStatementDeconstructionsByInferenceId(inference.id),
          variableTracker,
          extractionDefinition.copy(extractionInferences = tailInferences),
          substitutions,
          intendedPremises,
          intendedConclusion)
      case inference +: tailInferences =>
        provingContext.specificationInferenceOption match {
          case Some(specificationInference) if specificationInference.inference == inference =>
            applySpecification(
              currentStatement,
              specificationInference,
              variableTracker,
              extractionDefinition.copy(extractionInferences = tailInferences),
              substitutions,
              intendedPremises,
              intendedConclusion)
          case _ =>
            applySimpleExtraction(
              currentStatement,
              inference,
              variableTracker,
              extractionDefinition.copy(extractionInferences = tailInferences),
              _.prependExtractionStep(_),
              substitutions,
              intendedPremises,
              intendedConclusion)
        }
      case Nil =>
        extractionDefinition.reversalInference match {
          case Some(inference) =>
            applySimpleExtraction(
              currentStatement,
              inference,
              variableTracker,
              extractionDefinition.copy(reversalInference = None),
              _.prependReversal(_),
              substitutions,
              intendedPremises,
              intendedConclusion)
          case None =>
            extractionDefinition.leftRewrite match {
              case Some(inference) =>
                applyLeftRewrite(
                  currentStatement,
                  inference,
                  variableTracker,
                  extractionDefinition.copy(leftRewrite = None),
                  substitutions,
                  intendedPremises,
                  intendedConclusion)
              case None =>
                extractionDefinition.rightRewrite match {
                  case Some(inference) =>
                    applyRightRewrite(
                      currentStatement,
                      inference,
                      variableTracker,
                      extractionDefinition.copy(rightRewrite = None),
                      substitutions,
                      intendedPremises,
                      intendedConclusion)
                  case None =>
                    intendedConclusion match {
                      case Some(matchingConclusion) if matchingConclusion == currentStatement =>
                        Success(PartiallyAppliedExtraction.initial(matchingConclusion, variableTracker))
                      case Some(otherConclusion) =>
                        Failure(BadRequestException(s"Intended conclusion '$otherConclusion' did not match expected statement '$currentStatement'"))
                      case None =>
                        Success(PartiallyAppliedExtraction.initial(currentStatement, variableTracker))
                    }
                }
            }
        }
    }
  }

  private def applyExtractionsForInference(
    assertionStep: Step.AssertionStep,
    extractionDefinition: ExtractionDefinition,
    substitutions: Substitutions,
    intendedPremises: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Try[PartiallyAppliedExtraction] = {
    applyExtraction(assertionStep.statement, extractionDefinition, substitutions, intendedPremises, intendedConclusion, VariableTracker.fromInference(assertionStep.inference))
  }

  private def applyExtractionsForPremise(
    premise: Premise,
    extractionDefinition: ExtractionDefinition,
    substitutions: Substitutions,
    intendedPremises: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit stepProvingContext: StepProvingContext
  ): Try[PartiallyAppliedExtraction] = {
    applyExtraction(premise.statement, extractionDefinition, substitutions, intendedPremises, intendedConclusion, VariableTracker.fromStepContext)
  }

  def applyInferenceExtractionWithoutPremises(
    inferenceExtraction: InferenceExtraction,
    substitutions: Substitutions,
    intendedPremises: Option[Seq[Statement]] = None,
    intendedConclusion: Option[Statement] = None)(
    implicit provingContext: ProvingContext,
    substitutionContext: SubstitutionContext
  ): Option[(AppliedInferenceExtraction, Seq[Statement])] = {
    for {
      assertionStep <- Step.AssertionStep.forInference(inferenceExtraction.inference, substitutions)
      extraction <- ExtractionApplier.applyExtractionsForInference(
        assertionStep,
        inferenceExtraction.extractionDefinition,
        substitutions,
        intendedPremises,
        intendedConclusion
      ).toOption
      assertionStepWithCorrectConclusion = assertionStep.copy(statement = extraction.mainPremise) // mainPremise is equivalent to the existing conclusion here, but with the correct bound variable names
      appliedExtraction = AppliedInferenceExtraction(assertionStepWithCorrectConclusion, extraction.finalise)
      premises = assertionStepWithCorrectConclusion.premises.map(_.statement) ++ extraction.extractionPremises
    } yield (appliedExtraction, premises)
  }

  def getInferenceExtractionStepWithPremises(
    inferenceExtraction: InferenceExtraction,
    substitutions: Substitutions,
    unwrappers: Seq[Unwrapper],
    intendedPremises: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit stepProvingContext: StepProvingContext,
  ): Try[(Step.InferenceApplication, Seq[Step.TargetStep])] = {
    val wrappedStepContext = unwrappers.enhanceStepProvingContext
    for {
      (appliedExtraction, premises) <- applyInferenceExtractionWithoutPremises(
        inferenceExtraction,
        substitutions,
        intendedPremises,
        intendedConclusion)(
        implicitly,
        wrappedStepContext
      ).orBadRequest("Could not apply extraction")
      appliedExtractionStep = appliedExtraction.toProofStep
      (wrappedExtractionStep, wrappedPremises) = if (unwrappers.nonEmpty) {
        unwrappers.addNecessaryExtractions(appliedExtractionStep, premises)
      } else {
        (appliedExtractionStep, premises)
      }
      (premiseDerivations, targetSteps) = DerivationOrTargetFinder.findDerivationsOrTargets(wrappedPremises)
    } yield (InferenceWithPremiseDerivationsStep.ifNecessary(premiseDerivations, wrappedExtractionStep), targetSteps)
  }

  def getPremiseExtractionStepWithPremises(
    premise: Premise,
    premiseExtraction: PremiseExtraction,
    substitutions: Substitutions,
    intendedPremises: Option[Seq[Statement]],
    intendedConclusion: Option[Statement])(
    implicit stepProvingContext: StepProvingContext
  ): Try[(Statement, Option[Step], Seq[Step.TargetStep])] = {
    for {
      extraction <- ExtractionApplier.applyExtractionsForPremise(premise, premiseExtraction.extractionDefinition, substitutions, intendedPremises, intendedConclusion)
      (premiseDerivations, targetSteps) = DerivationOrTargetFinder.findDerivationsOrTargets(extraction.extractionPremises)
      extractionStep = Step.ExistingStatementExtractionStep.ifNecessary(premiseDerivations, extraction.finalise)
    } yield (extraction.conclusion, extractionStep, targetSteps)
  }

  /**
    * Groups the steps of an extraction by the definition deconstructions they follow.
    *
    * @param endsInReversal Whether the last step is a reversal of the extracted statement.
    */
  def groupStepsByDefinition(steps: Seq[PartiallyAppliedExtraction.ExtractionStep], endsInReversal: Boolean)(implicit provingContext: ProvingContext): Seq[AppliedExtractionStep] = {
    val deconstructionInferenceIds = provingContext.definitionDeconstructionInferenceIds
    val structuralSimplificationIds = provingContext.structuralSimplificationInferences.map(_._1.id).toSet

    var currentMainStep: Option[Step.AssertionStep] = None
    val currentUngroupedSteps = Seq.newBuilder[Step.AssertionStep]
    val stepsToReturn = Seq.newBuilder[AppliedExtractionStep]

    def isStructuralSimplification(step: Step.AssertionStep): Boolean = {
      structuralSimplificationIds.contains(step.inference.id)
    }

    def removeStructuralSimplifications(steps: Seq[Step.AssertionStep]): Seq[Step.AssertionStep] = {
      steps.filter(s => !isStructuralSimplification(s))
    }

    def removeNonEndStructuralSimplifications(steps: Seq[Step.AssertionStep]): Seq[Step.AssertionStep] = {
      @scala.annotation.tailrec
      def whileStructuralAtEnd(current: Seq[Step.AssertionStep], end: Seq[Step.AssertionStep]): Seq[Step.AssertionStep] = {
        current match {
          case init :+ last if isStructuralSimplification(last) =>
            whileStructuralAtEnd(init, last +: end)
          case _ =>
            removeStructuralSimplifications(current) ++ end
        }
      }

      whileStructuralAtEnd(steps, Nil)
    }

    def groupSteps(steps: Seq[Step.AssertionStep], isFinalGroup: Boolean): Unit = {
      currentMainStep match {
        case Some(step) =>
          stepsToReturn += DefinitionDeconstruction(step, removeNonEndStructuralSimplifications(steps), isFinalGroup && endsInReversal)
        case None =>
          stepsToReturn ++= (if (isFinalGroup) removeNonEndStructuralSimplifications(steps) else removeStructuralSimplifications(steps))
      }
    }

    for (currentStep <- steps) {
      currentStep match {
        case rearrangement: ConjunctionRearrangement =>
          // A rearrangement is always followed by a deconstruction, so ends the current group
          groupSteps(currentUngroupedSteps.result(), false)
          currentMainStep = None
          currentUngroupedSteps.clear()
          stepsToReturn += rearrangement
        case deconstructionStep@Step.AssertionStep(_, inference, _, _) if deconstructionInferenceIds.contains(inference.id) =>
          groupSteps(currentUngroupedSteps.result(), false)
          currentMainStep = Some(deconstructionStep)
          currentUngroupedSteps.clear()
        case step: Step.AssertionStep =>
          currentUngroupedSteps += step
      }
    }
    groupSteps(currentUngroupedSteps.result(), true)
    stepsToReturn.result()
  }
}
