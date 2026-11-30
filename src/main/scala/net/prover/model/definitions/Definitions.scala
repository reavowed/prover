package net.prover.model.definitions

import net.prover.entries.BookWithContext
import net.prover.model.*
import net.prover.model.definitions.ExpressionDefinition.ComponentType.{StatementComponent, TermComponent}
import net.prover.model.entries.DisplayShorthand
import net.prover.model.expressions.*
import net.prover.model.proof.SubstitutionContext
import net.prover.model.utils.ExpressionUtils
import net.prover.proving.extraction.{ExtractionCalculator, InferenceExtraction, SingleStatementExtractionInference, DoubleStatementExtractionInference}
import net.prover.proving.structure.inferences.*
import net.prover.proving.structure.statements.*
import net.prover.util.Direction

import scala.Ordering.Implicits.*
import scala.collection.mutable
import scala.util.Try

case class Definitions(allAvailableEntries: AvailableEntries) {

  def allInferences: Seq[Inference.FromEntry] = allAvailableEntries.allInferences
  lazy val inferenceEntries: Seq[Inference.Entry] = allAvailableEntries.allEntries.ofType[Inference.Entry]
  private val provingContext: ProvingContext = ProvingContext(allAvailableEntries, this)

  private val completenessByInference = mutable.Map.empty[String, Boolean]
  def isInferenceComplete(inference: Inference): Boolean = {
    completenessByInference.getOrElseUpdate(
      inference.id,
      allAvailableEntries.allInferencesWithContext.find(_._1.id == inference.id).exists { case (inference, entryWithContext) => inference.isComplete(entryWithContext) })
  }

  private lazy val inferencesWithExtractions: Seq[(Inference, Seq[InferenceExtraction])] = {
    allInferences.map { i => i -> ExtractionCalculator.getInferenceExtractions(i)(provingContext) }
  }

  lazy val allInferenceExtractions: Seq[InferenceExtraction] = {
    inferencesWithExtractions.flatMap(_._2).distinctBy(_.derivedSummary.id)
  }

  lazy val inferenceExtractionsByInferenceId: Map[String, Seq[InferenceExtraction]] = {
    inferencesWithExtractions.map(_.mapLeft(_.id)).toMap
  }

  lazy val deductionEliminationInferenceOption: Option[DeductionEliminationInference] = {
    allAvailableEntries.deductionDefinitionOption.flatMap { deductionDefinition =>
      inferenceEntries.iterator.collect {
        case inference @ Inference(
        _,
        Seq(deductionPremise @ deductionDefinition(StatementVariable(antecedentName, Nil), StatementVariable(consequentName, Nil)), antecedentPremise @ StatementVariable(antecedentName2, Nil)),
        StatementVariable(consequentName2, Nil)
        ) if antecedentName == antecedentName2 && consequentName == consequentName2 =>
          DeductionEliminationInference(inference, deductionPremise, antecedentPremise)
      }.headOption
    }
  }

  lazy val specificationInferenceOption: Option[SpecificationInference] = {
    allAvailableEntries.generalizationDefinitionOption.flatMap { generalizationDefinition =>
      inferenceEntries.iterator.collect {
        case inference @ Inference(
          _,
          Seq(singlePremise @ generalizationDefinition(_, StatementVariable(0, Seq(FunctionParameter(0, 0))))),
          StatementVariable(0, Seq(TermVariable(0, Nil)))
        ) =>
          SpecificationInference(inference, singlePremise, generalizationDefinition)
      }.headOption
    }
  }

  lazy val definedBinaryStatements: Seq[BinaryJoiner[_ <: Expression]] = Definitions.getDefinedBinaryStatements(allAvailableEntries.statementDefinitions, allAvailableEntries.displayShorthands, allAvailableEntries.termDefinitions)
  lazy val definedBinaryConnectives: Seq[BinaryConnective] = definedBinaryStatements.ofType[BinaryConnective]
  lazy val definedBinaryRelations: Seq[BinaryRelation] = definedBinaryStatements.ofType[BinaryRelation]

  def asBinaryStatement(statement: Statement)(implicit substitutionContext: SubstitutionContext): Option[BinaryStatement[_ <: Expression]] = {
    asBinaryConnectiveStatement(statement) orElse asBinaryRelationStatement(statement)
  }
  def asBinaryConnectiveStatement(statement: Statement)(implicit substitutionContext: SubstitutionContext): Option[BinaryConnectiveStatement] = {
    definedBinaryConnectives.mapFind(relation => relation.unapply(statement).map { case (lhs, rhs) => BinaryConnectiveStatement(relation, lhs, rhs)(statement) })
  }
  def asBinaryRelationStatement(statement: Statement)(implicit substitutionContext: SubstitutionContext): Option[BinaryRelationStatement] = {
    definedBinaryRelations.mapFind(relation => relation.unapply(statement).map { case (lhs, rhs) => BinaryRelationStatement(relation, lhs, rhs)(statement) })
  }

  lazy val reversals: Seq[Reversal[_ <: Expression]] = {
    implicit val substitutionContext: SubstitutionContext = SubstitutionContext.outsideProof
    for {
      inference <- inferenceEntries
      relation <- definedBinaryStatements
      premise <- inference.premises.single.toSeq
      if premise == relation.withVariables(0, 1) && inference.conclusion == relation.withVariables(1, 0)
    } yield relation.reversal(inference.summary, premise)
  }

  lazy val transitivities: Seq[Transitivity[_ <: Expression]] = {
    implicit val substitutionContext: SubstitutionContext = SubstitutionContext.outsideProof

    def find[T <: Expression : ExpressionLenses](inference: Inference): Option[Transitivity[T]] = (for {
      (firstPremise, secondPremise) <- inference.premises match {
        case Seq(a, b) => Seq((a, b))
        case _ => Nil
      }
      conclusionJoiner <- definedBinaryStatements.ofType[BinaryJoiner[T]]
      if inference.conclusion == conclusionJoiner.withVariables(0, 2)
      firstPremiseJoiner <- definedBinaryStatements.ofType[BinaryJoiner[T]]
      if firstPremise == firstPremiseJoiner.withVariables(0, 1)
      secondPremiseJoiner <- definedBinaryStatements.ofType[BinaryJoiner[T]]
      if secondPremise == secondPremiseJoiner.withVariables(1, 2)
    } yield Transitivity[T](firstPremiseJoiner, secondPremiseJoiner, conclusionJoiner, inference.summary)).headOption

    for {
      inference <- inferenceEntries
      result <- find[Statement](inference) orElse find[Term](inference)
    } yield result
  }

  lazy val expansions: Seq[Expansion[_ <: Expression]] = {
    inferenceEntries.mapCollect(Expansion.fromInference(_, this))
  }

  lazy val substitutions: Seq[Substitution] = {
    implicit val substitutionContext: SubstitutionContext = SubstitutionContext.outsideProof
    for {
      inference <- inferenceEntries
      relation <- inference.premises.headOption.flatMap(p => definedBinaryRelations.find(r => r.unapply(p).nonEmpty))
      if (inference match {
        case Inference(
          _,
          Seq(
            relation(TermVariable(a, Nil), TermVariable(b, Nil)),
            StatementVariable(phi, Seq(TermVariable(c, Nil)))),
        StatementVariable(psi, Seq(TermVariable(d, Nil)))
        ) if a == c && b == d && phi == psi =>
          true
        case _ =>
          false
      })
    } yield Substitution(relation, inference.summary)
  }

  lazy val equalityOption: Option[Equality] = {
    for {
      definition <- allAvailableEntries.statementDefinitions.find(_.attributes.contains("equality"))
      relation = BinaryRelationFromDefinition(definition)
      expansion <- expansions.ofType[RelationExpansion].find(e => e.sourceJoiner == relation && e.resultJoiner == relation)
      substitution <- substitutions.find(_.relation == relation)
      reversal <- reversals.ofType[Reversal[Term]].find(_.joiner == relation)
      transitivity <- transitivities.ofType[Transitivity[Term]].find(_.isTransitivityForJoiner(relation))
    } yield Equality(relation, expansion, substitution, reversal, transitivity)
  }

  lazy val generalizationDistributions: Map[BinaryJoiner[Statement], Inference] = {
    implicit val substitutionContext: SubstitutionContext = SubstitutionContext.outsideProof
    (for {
      generalizationDefinition <- allAvailableEntries.generalizationDefinitionOption.toSeq
      inference <- inferenceEntries
      connective <- definedBinaryConnectives
      case (generalizationDefinition(_, StatementVariable(a, Seq(FunctionParameter(0, 0)))), generalizationDefinition(_, StatementVariable(b, Seq(FunctionParameter(0, 0))))) <- connective.unapply(inference.conclusion)
      if inference.premises == Seq(generalizationDefinition("", connective(StatementVariable(a, Seq(FunctionParameter(0, 0))), StatementVariable(b, Seq(FunctionParameter(0, 0))))(SubstitutionContext.withExtraParameters(1))))
    } yield connective -> inference).toMap
  }
  lazy val deductionDistributions: Map[BinaryJoiner[Statement], Inference] = {
    implicit val substitutionContext: SubstitutionContext = SubstitutionContext.outsideProof
    (for {
      deductionDefinition <- allAvailableEntries.deductionDefinitionOption.toSeq
      inference <- inferenceEntries
      connective <- definedBinaryConnectives
      case (deductionDefinition(StatementVariable(a, Nil), StatementVariable(b, Nil)), deductionDefinition(StatementVariable(c, Nil), StatementVariable(d, Nil))) <- connective.unapply(inference.conclusion)
      if a == c
      if inference.premises == Seq(deductionDefinition(StatementVariable(a, Nil), connective(StatementVariable(b, Nil), StatementVariable(d, Nil))))
    } yield connective -> inference).toMap
  }

  /**
    * The inference extractions that can be used to rearrange terms: those whose premises just restrict their variables to
    * constant sets, e.g. `a ∈ ℕ`. These include extractions via qualified definitions, whose qualifier variables are
    * fixed by facts - e.g. `a + b = b + a` from "Natural Addition is Commutative" via "Definition of Commutative on A",
    * with A fixed as ℕ by the fact `+ℕ is a binary operation on ℕ`. They're preferred to bare extractions with the same
    * conclusion (e.g. with premises `a ∈ baseSet(+ℕ)`), as their premises are easier to prove.
    */
  private lazy val rearrangementInferences: Seq[RearrangementInference] = {
    implicit val substitutionContext: SubstitutionContext = SubstitutionContext.outsideProof
    def hasOnlyTermVariables(inferenceExtraction: InferenceExtraction): Boolean = {
      inferenceExtraction.variableDefinitions.statements.isEmpty && inferenceExtraction.variableDefinitions.hasNoApplications
    }
    def isRestrictionToConstantSet(premise: Statement): Boolean = {
      asBinaryRelationStatement(premise).exists { case BinaryRelationStatement(_, left, right) =>
        ExpressionUtils.isSimpleTermVariable(left) && ExpressionUtils.isCombinationOfTermConstants(right)
      }
    }
    val direct = for {
      inferenceExtraction <- allInferenceExtractions
      if hasOnlyTermVariables(inferenceExtraction) &&
        inferenceExtraction.conclusion.usedVariables.usesAll(inferenceExtraction.variableDefinitions) &&
        inferenceExtraction.premises.forall(isRestrictionToConstantSet)
    } yield RearrangementInference.direct(inferenceExtraction)
    val qualifiedDeconstructionIds = provingContext.qualifiedDeconstructionInferenceIds
    val factStatements = facts.map(_.statement)
    def withFixedVariables(inferenceExtraction: InferenceExtraction): Option[RearrangementInference] = {
      val numberOfVariables = inferenceExtraction.variableDefinitions.terms.length
      val conclusionVariables = inferenceExtraction.conclusion.usedVariables.terms.variableIndices.distinct.sorted
      val otherVariables = (0 until numberOfVariables).filterNot(conclusionVariables.contains).toSet
      // The premises that only mention the other variables, e.g. `+ℕ is a binary operation on A`, which fix them by
      // matching facts - the rest, e.g. `a ∈ A`, become restrictions of the rearranged terms once they're fixed
      val (fixingPremises, otherPremises) = inferenceExtraction.premises.partition { premise =>
        val premiseVariables = premise.usedVariables.terms.variableIndices
        premiseVariables.nonEmpty && premiseVariables.forall(otherVariables.contains)
      }
      for {
        _ <- Option.when(otherVariables.nonEmpty)(())
        // Each of them must match exactly one fact
        fixedSubstitutions <- fixingPremises.foldLeft(Option(Substitutions.Possible.empty)) { (substitutionsSoFar, premise) =>
          for {
            soFar <- substitutionsSoFar
            matchingSubstitutions <- factStatements.flatMap(premise.calculateSubstitutions(_, soFar)).distinct.single
          } yield matchingSubstitutions
        }
        fixedValues <- otherVariables.toSeq.sorted.map(i => fixedSubstitutions.terms.get(i).map(i -> _)).traverseOption.map(_.toMap)
        // The rearranged terms, numbered in order
        renumbering = Substitutions(Nil, (0 until numberOfVariables).map(i => fixedValues.getOrElse(i, TermVariable(conclusionVariables.indexOf(i), Nil))))
        conclusion <- inferenceExtraction.conclusion.applySubstitutions(renumbering)
        renumberedOtherPremises <- otherPremises.map(_.applySubstitutions(renumbering)).traverseOption
        if renumberedOtherPremises.forall(isRestrictionToConstantSet)
      } yield RearrangementInference(inferenceExtraction, conclusion, (0 until numberOfVariables).map(fixedValues.get))
    }
    val qualified = for {
      inferenceExtraction <- allInferenceExtractions
      if hasOnlyTermVariables(inferenceExtraction) &&
        inferenceExtraction.extractionDefinition.extractionInferences.exists(i => qualifiedDeconstructionIds.contains(i.id))
      rearrangementInference <- withFixedVariables(inferenceExtraction)
    } yield rearrangementInference
    qualified ++ direct.filterNot(d => qualified.exists(_.conclusion == d.conclusion))
  }

  lazy val rearrangeableOperators: Seq[RearrangeableOperator] = {
    implicit val substitutionContext: SubstitutionContext = SubstitutionContext.outsideProof
    def findCommutativities(equality: Equality): Seq[(BinaryOperator, Commutativity)] = {
      for {
        inferenceExtraction <- rearrangementInferences
        if !inferenceExtraction.inferenceExtraction.extractionDefinition.reversalInference.contains(equality.reversal.inference)
        (l, r) <- equality.unapply(inferenceExtraction.conclusion)
        if ExpressionUtils.getCombinationOfSimpleTermVariables(l).contains(Seq(0, 1))
        operator = BinaryOperator(l)
        if r == operator(TermVariable(1), TermVariable(0))
      } yield (operator, Commutativity(operator, inferenceExtraction))
    }
    def findAssociativity(operator: BinaryOperator, equality: Equality): Option[Associativity] = {
      rearrangementInferences
        .mapFind { inferenceExtraction =>
          for {
            case (operator(TermVariable(0, Nil), operator(TermVariable(1, Nil), TermVariable(2, Nil))), operator(operator(TermVariable(0, Nil), TermVariable(1, Nil)), TermVariable(2, Nil))) <- equality.unapply(inferenceExtraction.conclusion)
          } yield Associativity(operator, inferenceExtraction)
        }
    }
    def getOperator(operator: BinaryOperator, commutativity: Commutativity, associativity: Associativity, equality: Equality): RearrangeableOperator = {
      val leftIdentities = rearrangementInferences.mapCollect { inferenceExtraction =>
        for {
          case (operator(identityConstant, TermVariable(0, Nil)), TermVariable(0, Nil)) <- equality.unapply(inferenceExtraction.conclusion)
          if ExpressionUtils.isCombinationOfTermConstants(identityConstant)
        } yield LeftIdentity(operator, identityConstant, inferenceExtraction)
      }
      val rightIdentities = rearrangementInferences.mapCollect { inferenceExtraction =>
        for {
          case (operator(TermVariable(0, Nil), identityConstant), TermVariable(0, Nil)) <- equality.unapply(inferenceExtraction.conclusion)
          if ExpressionUtils.isCombinationOfTermConstants(identityConstant)
        } yield RightIdentity(operator, identityConstant, inferenceExtraction)
      }
      val doubleSidedIdentity = for {
        leftIdentity <- leftIdentities.single
        rightIdentity <- rightIdentities.single
        if leftIdentity.identityTerm == rightIdentity.identityTerm
      } yield DoubleSidedIdentity(operator, leftIdentity.identityTerm, leftIdentity, rightIdentity)
      val leftAbsorbers = rearrangementInferences.mapCollect { inferenceExtraction =>
        for {
          case (operator(absorberConstant, TermVariable(0, Nil)), rhs) <- equality.unapply(inferenceExtraction.conclusion)
          if rhs == absorberConstant && ExpressionUtils.isCombinationOfTermConstants(absorberConstant)
        } yield LeftAbsorber(operator, absorberConstant, inferenceExtraction)
      }
      val rightAbsorbers = rearrangementInferences.mapCollect { inferenceExtraction =>
        for {
          case (operator(TermVariable(0, Nil), absorberConstant), rhs) <- equality.unapply(inferenceExtraction.conclusion)
          if rhs == absorberConstant && ExpressionUtils.isCombinationOfTermConstants(absorberConstant)
        } yield RightAbsorber(operator, absorberConstant, inferenceExtraction)
      }
      val inverse = (for {
        doubleSidedIdentity <- doubleSidedIdentity.toSeq
        identityTerm = doubleSidedIdentity.identityTerm
        rightInverseInferenceExtraction <- rearrangementInferences
        case (operator(TermVariable(0, Nil), inverseTerm), `identityTerm`) <- equality.unapply(rightInverseInferenceExtraction.conclusion).toSeq
        if ExpressionUtils.getSingleSimpleTermVariable(inverseTerm).contains(0)
        leftInverseInferenceExtraction <- rearrangementInferences
        if leftInverseInferenceExtraction.conclusion == equality(operator(inverseTerm, TermVariable(0, Nil)), identityTerm)
        inverseOperator = UnaryOperator(inverseTerm)
      } yield DoubleSidedInverse(
        operator,
        inverseOperator,
        doubleSidedIdentity,
        RightInverse(operator, inverseOperator, doubleSidedIdentity, rightInverseInferenceExtraction),
        LeftInverse(operator, inverseOperator, doubleSidedIdentity, leftInverseInferenceExtraction))).headOption
      RearrangeableOperator(operator, commutativity, associativity, leftIdentities, rightIdentities, doubleSidedIdentity, leftAbsorbers, rightAbsorbers, inverse)
    }
    for {
      equality <- equalityOption.toSeq
      (operator, commutativity) <- findCommutativities(equality)
      associativity <- findAssociativity(operator, equality)
    } yield getOperator(operator, commutativity, associativity, equality)
  }
  lazy val leftDistributivities: Seq[LeftDistributivity] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof
    for {
      equality <- equalityOption.toSeq
      inferenceExtraction <- rearrangementInferences
      distributor <- rearrangeableOperators
      distributee <- rearrangeableOperators
      case (
        distributor(TermVariable(0, Nil), distributee(TermVariable(1, Nil), TermVariable(2, Nil))),
        distributee(distributor(TermVariable(0, Nil), TermVariable(1, Nil)), distributor(TermVariable(0, Nil), TermVariable(2, Nil)))
      ) <- equality.unapply(inferenceExtraction.conclusion).toSeq
    } yield LeftDistributivity(distributor, distributee, inferenceExtraction)
  }
  lazy val rightDistributivities: Seq[RightDistributivity] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof
    for {
      equality <- equalityOption.toSeq
      inferenceExtraction <- rearrangementInferences
      distributor <- rearrangeableOperators
      distributee <- rearrangeableOperators
      case (
        distributor(distributee(TermVariable(0, Nil), TermVariable(1, Nil)), TermVariable(2, Nil)),
        distributee(distributor(TermVariable(0, Nil), TermVariable(2, Nil)), distributor(TermVariable(1, Nil), TermVariable(2, Nil)))
      ) <- equality.unapply(inferenceExtraction.conclusion).toSeq
    } yield RightDistributivity(distributor, distributee, inferenceExtraction)
  }

  lazy val unaryOperators: Seq[UnaryOperator] = rearrangeableOperators.flatMap(_.inverse).map(_.inverseOperator)
  lazy val leftOperatorExtractions: Seq[LeftOperatorExtraction] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof
    for {
      equality <- equalityOption.toSeq
      unaryOperator <- unaryOperators
      rearrangeableOperator <- rearrangeableOperators
      binaryOperator = rearrangeableOperator.operator
      inferenceExtraction <- rearrangementInferences
      case (
        binaryOperator(unaryOperator(TermVariable(0, Nil)), TermVariable(1, Nil)),
        unaryOperator(binaryOperator(TermVariable(0, Nil), TermVariable(1, Nil)))
      ) <- equality.unapply(inferenceExtraction.conclusion)
    } yield LeftOperatorExtraction(unaryOperator, binaryOperator, inferenceExtraction)
  }
  lazy val rightOperatorExtractions: Seq[RightOperatorExtraction] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof
    for {
      equality <- equalityOption.toSeq
      unaryOperator <- unaryOperators
      rearrangeableOperator <- rearrangeableOperators
      binaryOperator = rearrangeableOperator.operator
      inferenceExtraction <- rearrangementInferences
      case (
        binaryOperator(TermVariable(0, Nil), unaryOperator(TermVariable(1, Nil))),
        unaryOperator(binaryOperator(TermVariable(0, Nil), TermVariable(1, Nil)))
      ) <- equality.unapply(inferenceExtraction.conclusion)
    } yield RightOperatorExtraction(unaryOperator, binaryOperator, inferenceExtraction)
  }
  lazy val inverseDistributivities: Seq[InverseDistributivity] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof
    (for {
      equality <- equalityOption.toSeq
      rearrangeableOperator <- rearrangeableOperators
      binaryOperator = rearrangeableOperator.operator
      inverse <- rearrangeableOperator.inverse.toSeq
      unaryOperator = inverse.inverseOperator
      inferenceExtraction <- rearrangementInferences
      case (
        unaryOperator(binaryOperator(TermVariable(0, Nil), TermVariable(1, Nil))),
        binaryOperator(unaryOperator(TermVariable(0, Nil)), unaryOperator(TermVariable(1, Nil)))
      ) <- equality.unapply(inferenceExtraction.conclusion)
    } yield InverseDistributivity(unaryOperator, rearrangeableOperator, inferenceExtraction)).distinctBy(d => (d.inverseOperator, d.operator))
  }
  lazy val doubleInverses: Seq[DoubleInverse] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof
    val all = for {
      equality <- equalityOption.toSeq
      unaryOperator <- unaryOperators
      inferenceExtraction <- rearrangementInferences
      (lhs, rhs) <- equality.unapply(inferenceExtraction.conclusion).toSeq
      doubleInverse <- (lhs, rhs) match {
        case (unaryOperator(unaryOperator(TermVariable(0, Nil))), TermVariable(0, Nil)) =>
          Some(DoubleInverse(unaryOperator, inferenceExtraction, isStatedAsIntroduction = false))
        case (TermVariable(0, Nil), unaryOperator(unaryOperator(TermVariable(0, Nil)))) =>
          Some(DoubleInverse(unaryOperator, inferenceExtraction, isStatedAsIntroduction = true))
        case _ =>
          None
      }
    } yield doubleInverse
    // Prefer an inference that removes the double inverse directly
    all.sortBy(_.isStatedAsIntroduction).distinctBy(_.inverseOperator)
  }
  lazy val derivedOperators: Seq[DerivedOperatorDefinition] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof
    (for {
      equality <- equalityOption.toSeq
      baseOperator <- rearrangeableOperators
      inverse <- baseOperator.inverse.toSeq
      inverseOperator = inverse.inverseOperator
      inferenceExtraction <- rearrangementInferences
      (lhs, rhs) <- equality.unapply(inferenceExtraction.conclusion).toSeq
      if ExpressionUtils.getCombinationOfSimpleTermVariables(lhs).contains(Seq(0, 1))
      operator = BinaryOperator(lhs)
      if operator != baseOperator.operator
      if rhs == baseOperator(TermVariable(0, Nil), inverseOperator(TermVariable(1, Nil)))
    } yield DerivedOperatorDefinition(operator, baseOperator, inverseOperator, inferenceExtraction)).distinctBy(_.operator)
  }

  def getPossiblePremiseDesimplifications(premise: Statement): Seq[DerivedPremise] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof
    def directly = DirectPremise(premise)
    def byDesimplifying = for {
      conclusionSimplificationInference <- conclusionSimplificationInferences
      inference = conclusionSimplificationInference.inference
      substitutions <- inference.conclusion.calculateSubstitutions(premise).flatMap(_.confirmTotality(inference.variableDefinitions)).toSeq
      substitutedInferencePremises <- inference.premises.map(_.applySubstitutions(substitutions)).traverseOption.toSeq
      innerDesimplifications <- getPossiblePremiseDesimplifications(substitutedInferencePremises)
    } yield DesimplifiedPremise(premise, conclusionSimplificationInference, innerDesimplifications)

    directly +: byDesimplifying
  }

  def getPossiblePremiseDesimplifications(premises: Seq[Statement]): Seq[Seq[DerivedPremise]] = {
    premises.foldProduct(getPossiblePremiseDesimplifications)
  }

  lazy val premiseRelationSimplificationInferences: Map[BinaryRelation, Seq[PremiseRelationSimplificationInference]] = {
    PremiseRelationSimplificationInference.getAll(this)
  }

  lazy val conclusionRelationSimplificationInferences: Map[BinaryRelation, Seq[ConclusionRelationSimplificationInference]] = {
    ConclusionRelationSimplificationInference.getAll(this)
  }

  lazy val relationRewriteInferences: Seq[RelationRewriteInference] = RelationRewriteInference.getAll(this)

  lazy val chainableRewriteInferences: Seq[ChainableRewriteInference] = ChainableRewriteInference.getAll(this)

  // An inference such as `φ,ψ ⊢ φ∧ψ` or `φ ⊢ φ∨ψ` that can be run in reverse to allow a target conclusion to be
  // decomposed into smaller parts
  lazy val conclusionSimplificationInferences: Seq[ConclusionSimplificationInference] = allInferences.filter {
    case inference
      if inference.premises.nonEmpty &&
        inference.premises.forall(_.complexity < inference.conclusion.complexity) &&
        inference.conclusion.usedVariables.usesAll(inference.variableDefinitions) &&
        inference.variableDefinitions.hasNoApplications &&
        inference.premises.forall(_.referencedDefinitions.subsetOf(inference.conclusion.referencedDefinitions))
    =>
      true
    case _ =>
      false
  }.map(ConclusionSimplificationInference(_))

  lazy val termDefinitionRemovals: Map[TermDefinition, Seq[InferenceExtraction]] = {
    allAvailableEntries.termDefinitions.map { termDefinition =>
      termDefinition -> (for {
        inferenceExtraction <- inferenceExtractionsByInferenceId(termDefinition.definitionInference.id)
        if inferenceExtraction.conclusion.referencedDefinitions.contains(termDefinition) &&
          !inferenceExtraction.premises.exists(_.referencedDefinitions.contains(termDefinition)) &&
          inferenceExtraction.conclusion.usedVariables.usesAll(inferenceExtraction.variableDefinitions)
      } yield inferenceExtraction)
    }.toMap
  }

  lazy val singleStatementExtractionInferences: Seq[SingleStatementExtractionInference] = inferenceEntries.mapCollect(SingleStatementExtractionInference.fromInference)
  lazy val doubleStatementExtractionInferences: Seq[DoubleStatementExtractionInference] = inferenceEntries.mapCollect(DoubleStatementExtractionInference.fromInference)

  lazy val termRewriteInferences: Seq[TermRewriteInference] = {
    implicit val substitutionContext: SubstitutionContext = SubstitutionContext.outsideProof
    // Uniqueness results are all very general and could in theory match any term. Excluding them costs little, as they
    // are in general significant enough results to deserve their own step anyway.
    val uniquenessInferenceIds = allInferences.ofType[Inference.TermUniqueness].map(_.id).toSet
    for {
      equality <- equalityOption.toSeq
      inferenceExtraction <- allInferenceExtractions
      if !uniquenessInferenceIds.contains(inferenceExtraction.inference.id)
      (lhs, rhs) <- equality.unapply(inferenceExtraction.conclusion)
    } yield TermRewriteInference(inferenceExtraction, lhs, rhs)
  }
  lazy val prospectiveTermRewriteInferences: Seq[TermRewriteInference] = {
    termRewriteInferences.filter { case TermRewriteInference(_, left, right) =>
      left.usedVariables.contains(right.usedVariables)
    }
  }
  lazy val termSimplificationInferences: Seq[TermRewriteInference] = {
    termRewriteInferences.filter { case TermRewriteInference(_, left, right) =>
      left.complexity > right.complexity && left.usedVariables.contains(right.usedVariables)
    }
  }
  lazy val termDesimplificationInferences: Seq[TermRewriteInference] = {
    termRewriteInferences.filter { case TermRewriteInference(_, left, right) =>
      left.complexity < right.complexity && right.usedVariables.contains(left.usedVariables)
    }
  }

  lazy val statementDefinitionDeconstructions: Seq[Inference] = {
    @scala.annotation.tailrec
    def isBinaryDefinitionWithinUnaryDefinition(firstPremise: Statement, secondPremise: Statement, conclusion: Statement): Boolean = {
      (firstPremise, secondPremise, conclusion) match {
        case (StatementVariable(v1, Nil), StatementVariable(v2, Nil), DefinedStatement(Seq(StatementVariable(v3, Nil), StatementVariable(v4, Nil)), _))
          if (v1 == v3) && (v2 == v4)
        =>
          true
        case (DefinedStatement(Seq(innerFirstPremise: Statement), firstDefinition), DefinedStatement(Seq(innerSecondPremise: Statement), secondDefinition), DefinedStatement(Seq(innerConclusion: Statement), conclusionDefinition))
          if firstDefinition == conclusionDefinition && secondDefinition == conclusionDefinition
        =>
          isBinaryDefinitionWithinUnaryDefinition(innerFirstPremise, innerSecondPremise, innerConclusion)
        case _ =>
          false
      }
    }

    inferenceEntries.collect {
      case inference @ Inference(_, Seq(firstPremise, secondPremise), conclusion) if isBinaryDefinitionWithinUnaryDefinition(firstPremise, secondPremise, conclusion) =>
        inference
    }
  }
  lazy val structuralSimplificationInferences: Seq[(Inference, Statement)] = {
    inferenceEntries.collect {
      case inference @ Inference(
        _,
        Seq(singlePremise @ DefinedStatement(components, _)),
        conclusion
      ) if conclusion.asOptionalInstanceOf[StatementVariable].exists(components.contains) =>
        (inference, singlePremise)
    }
  }

  lazy val facts: Seq[Fact] = {
    for {
      inferenceExtraction <- allInferenceExtractions
      if inferenceExtraction.premises.isEmpty && inferenceExtraction.variableDefinitions.isEmpty
    } yield Fact(inferenceExtraction)
  }

  lazy val simpleAssertionInferences: Seq[InferenceExtraction] = {
    for {
      inferenceExtraction <- allInferenceExtractions
      if inferenceExtraction.premises.isEmpty &&
        inferenceExtraction.variableDefinitions.statements.isEmpty &&
        inferenceExtraction.variableDefinitions.terms.nonEmpty &&
        inferenceExtraction.variableDefinitions.hasNoApplications
    } yield inferenceExtraction
  }

  lazy val statementDeductionInferences: Seq[(Inference, Statement, Statement, Int, Int, Direction)] = {
    implicit val substitutionContext = SubstitutionContext.outsideProof
    for {
      deductionDefinition <- allAvailableEntries.deductionDefinitionOption.toSeq
      result <- for {
        inference <- allInferences
        case Seq(firstPremise @ deductionDefinition(StatementVariable(a, Nil), StatementVariable(b, Nil)), otherPremise: DefinedStatement) <- Seq(inference.premises)
        swapper <- Seq(Direction.Forward, Direction.Reverse)
        (premiseIndex, conclusionIndex) = swapper.swapSourceAndResult(a, b)
        if inference.variableDefinitions.terms.isEmpty && inference.variableDefinitions.hasNoApplications
        if otherPremise.usedVariables.statements.variableIndices.contains(premiseIndex) && inference.conclusion.usedVariables.statements.variableIndices.contains(conclusionIndex)
        if otherPremise.applySubstitutions(Substitutions(inference.variableDefinitions.statements.indices.map { i => StatementVariable(if (i == premiseIndex) conclusionIndex else i)}, Nil)).contains(inference.conclusion)
      } yield (inference, firstPremise, otherPremise, premiseIndex, conclusionIndex, swapper)
    } yield result
  }

  object WrappedStatementVariable {
    def unapply(statement: Statement): Option[Int] = statement match {
      case DefinedStatement(Seq(StatementVariable(index, Nil)), _) => Some(index)
      case DefinedStatement(Seq(WrappedStatementVariable(index)), _) => Some(index)
      case _ => None
    }
  }

  lazy val statementDefinitionIntroductionInferences: Seq[(Inference, Statement)] = {
    allInferences.collect {
      case inference @ Inference(_, Seq(premise @ StatementVariable(name, Nil)), WrappedStatementVariable(conclusionName))
        if conclusionName == name
      => (inference, premise)
    }
  }
  lazy val statementDefinitionEliminationInferences: Seq[(Inference, Statement)] = {
    allInferences.collect {
      case inference @ Inference(_, Seq(premise @ WrappedStatementVariable(premiseName)), StatementVariable(name, Nil))
        if premiseName == name
      => (inference, premise)
    }
  }

  override def toString: String = s"Definitions (${allAvailableEntries.allEntries.length} entries)"
}

object Definitions {
  def apply(books: Seq[BookWithContext]): Definitions = {
    Definitions(AvailableEntries.forBooks(books))
  }

  def getDefinedBinaryStatements(statementDefinitions: Seq[StatementDefinition], shorthands: Seq[DisplayShorthand], termDefinitions: Seq[TermDefinition]): Seq[BinaryJoiner[_ <: Expression]] = {
    def fromDefinitions = for {
      definition <- statementDefinitions
      if definition.format.baseFormatString == s"%1 %0 %2"
      result <- definition.componentTypes match {
        case Seq(_: StatementComponent, _: StatementComponent) => Some(BinaryConnective(definition))
        case Seq(_: TermComponent, _: TermComponent) => Some(BinaryRelationFromDefinition(definition))
        case _ => None
      }
    } yield result

    def fromGeneralShorthands = for {
      shorthand <- shorthands
      if shorthand.template.isInstanceOf[DefinedStatementTemplate]
      if shorthand.template.variables.length == 3
      Seq(lhsIndex, symbolIndex, rhsIndex) <- "%(\\d) %(\\d) %(\\d)".r.unapplySeq(shorthand.format.baseFormatString).map(_.map(_.toInt)).toSeq
      if lhsIndex != symbolIndex && lhsIndex != rhsIndex && symbolIndex != rhsIndex
      lhsVariable = shorthand.template.variables(lhsIndex)
      symbolVariable = shorthand.template.variables(symbolIndex)
      rhsVariable = shorthand.template.variables(rhsIndex)
      if lhsVariable.isInstanceOf[TermVariableTemplate] && symbolVariable.isInstanceOf[TermVariableTemplate] && rhsVariable.isInstanceOf[TermVariableTemplate]
      if shorthand.conditions.forall(_._1 == symbolVariable.name)
      definition <- termDefinitions
      if definition.componentTypes.isEmpty
      if shorthand.conditions.map(_._2).forall(definition.attributes.contains)
    } yield BinaryRelationFromGeneralShorthand(definition, shorthand, lhsVariable.name, rhsVariable.name, symbolVariable.name)

    def fromSpecificShorthands = for {
      shorthand <- shorthands
      if shorthand.template.isInstanceOf[DefinedStatementTemplate]
      if shorthand.template.variables.length == 2
      Seq(lhsIndexText, symbol, rhsIndexText) <- "%(\\d) (.) %(\\d)".r.unapplySeq(shorthand.format.baseFormatString).toSeq
      lhsIndex <- Try(lhsIndexText.toInt).toOption
      rhsIndex <- Try(rhsIndexText.toInt).toOption
      if lhsIndex != rhsIndex
      lhsVariable = shorthand.template.variables(lhsIndex)
      rhsVariable = shorthand.template.variables(rhsIndex)
      if lhsVariable.isInstanceOf[TermVariableTemplate] && rhsVariable.isInstanceOf[TermVariableTemplate]
      if shorthand.conditions.isEmpty
    } yield BinaryRelationFromSpecificShorthand(symbol, shorthand, lhsVariable.name, rhsVariable.name)

    (fromDefinitions ++ fromGeneralShorthands ++ fromSpecificShorthands).reverse
  }
}
