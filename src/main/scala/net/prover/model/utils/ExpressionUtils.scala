package net.prover.model.utils

import net.prover.model._
import net.prover.model.definitions.TermDefinition
import net.prover.model.entries.{PropertyDefinitionOnType, TypeDefinition, TypeQualifierDefinition}
import net.prover.model.expressions._
import net.prover.model.proof.{Step, SubstitutionContext}
import net.prover.proving.structure.definitions.ConjunctionDefinition

import scala.reflect.ClassTag

object ExpressionUtils {
  trait TypeLikeStatement {
    def typeDefinition: TypeDefinition
    def mainTerm: Term
    def baseStatement: Statement
    def qualifierTerms: Seq[Term]
    def matchesBase(other: TypeLikeStatement): Boolean = {
      typeDefinition == other.typeDefinition && mainTerm == other.mainTerm
    }
    def matchesWithQualifierTerms(other: TypeLikeStatement): Boolean = {
      matchesBase(other) && qualifierTerms == other.qualifierTerms
    }
  }
  /**
    * A statement that a term is of a type, possibly with a qualifier and properties - e.g. "∘ is an associative
    * commutative binary operation on A", i.e.
    * `(((∘ is a binary operation) ∧ (∘ is on A)) ∧ (∘ is associative)) ∧ (∘ is commutative)`.
    *
    * @param typeAndQualifierStatement The type statement, along with its qualifier if there is one - e.g.
    *                                  `(∘ is a binary operation) ∧ (∘ is on A)`.
    * @param properties Each property, in the order they're conjoined onto the type and qualifier.
    * @param baseStatement The whole statement.
    */
  case class TypeStatement(
    typeDefinition: TypeDefinition,
    mainTerm: Term,
    qualifierTerms: Seq[Term],
    explicitQualifier: Option[TypeQualifierDefinition],
    properties: Seq[TypePropertyStatement],
    typeAndQualifierStatement: Statement,
    baseStatement: Statement
  ) extends TypeLikeStatement {
    /** Whether there's more than just the type itself, i.e. whether the statement is a conjunction of parts. */
    def isCompound: Boolean = explicitQualifier.nonEmpty || properties.nonEmpty

    /**
      * The parts that the statement can be split into directly: the type and qualifier and each property if there are
      * properties, and otherwise the type and the qualifier. Each part is paired with the steps that extract it, by
      * taking conjuncts.
      */
    def partExtractions(
      conjunctionDefinition: ConjunctionDefinition,
      conjunctStep: (Statement, Boolean) => Option[Step.AssertionStep]
    ): Seq[Seq[Step.AssertionStep]] = {
      def extract(path: Seq[Boolean]): Option[Seq[Step.AssertionStep]] = {
        path.foldLeft(Option((baseStatement, Seq.empty[Step.AssertionStep]))) { case (soFar, takeLeft) =>
          for {
            (current, steps) <- soFar
            step <- conjunctStep(current, takeLeft)
          } yield (step.statement, steps :+ step)
        }.map(_._2)
      }
      val numberOfProperties = properties.length
      val paths = if (numberOfProperties > 0) {
        Seq.fill(numberOfProperties)(true) +: properties.indices.map(i => Seq.fill(numberOfProperties - 1 - i)(true) :+ false)
      } else {
        Seq(Seq(true), Seq(false))
      }
      paths.flatMap(extract)
    }

    /**
      * The part of this statement that a statement with the given parts would match, rearranged into the same order -
      * e.g. `(∘ is a binary operation ∧ ∘ is on A) ∧ ∘ is commutative` from "∘ is an associative commutative binary
      * operation on A". The pattern must have the same type and qualifier, and some of the same properties if this
      * statement has any. A pattern without properties is only matched if this statement doesn't have any either: it
      * applies instead to the type and qualifier, once they have been extracted.
      */
    def matchingPart(pattern: TypeStatement, conjunctionDefinition: ConjunctionDefinition): Option[Statement] = {
      if (pattern.typeDefinition == typeDefinition &&
        pattern.explicitQualifier == explicitQualifier &&
        pattern.properties.nonEmpty == properties.nonEmpty
      ) {
        pattern.properties.foldLeft(Option(typeAndQualifierStatement)) { case (soFar, patternProperty) =>
          for {
            current <- soFar
            property <- properties.find(_.propertyDefinitionOnType == patternProperty.propertyDefinitionOnType)
          } yield conjunctionDefinition(current, property.baseStatement)
        }
      } else None
    }

    /**
      * The steps that build the given statement from the conjuncts of this one, combining them with the given
      * conjunction introduction - e.g. `(∘ is a binary operation ∧ ∘ is on A) ∧ ∘ is commutative` from "∘ is an
      * associative commutative binary operation on A". Extracting the conjuncts needs no steps, as they're
      * simplifications of this statement.
      */
    def rearrangementSteps(
      target: Statement,
      conjunctionDefinition: ConjunctionDefinition,
      conjunctionIntroduction: Inference)(
      using SubstitutionContext
    ): Option[Seq[Step.AssertionStep]] = {
      def subconjunctions(statement: Statement): Seq[Statement] = {
        statement +: conjunctionDefinition.unapply(statement).toSeq.flatMap { case (first, second) => subconjunctions(first) ++ subconjunctions(second) }
      }
      val known = subconjunctions(baseStatement).toSet
      def build(target: Statement): Option[Seq[Step.AssertionStep]] = {
        if (known.contains(target)) {
          Some(Nil)
        } else {
          for {
            (first, second) <- conjunctionDefinition.unapply(target)
            firstSteps <- build(first)
            secondSteps <- build(second)
            substitutions <- conjunctionIntroduction.conclusion.calculateSubstitutions(target).flatMap(_.confirmTotality(conjunctionIntroduction.variableDefinitions))
            step <- Step.AssertionStep.forInference(conjunctionIntroduction, substitutions)
          } yield firstSteps ++ secondSteps :+ step
        }
      }
      build(target).map(_.distinctBy(_.statement))
    }
  }
  case class TypeQualifierStatement(typeQualifierDefinition: TypeQualifierDefinition, mainTerm: Term, qualifierTerms: Seq[Term], baseStatement: Statement) extends TypeLikeStatement {
    override def typeDefinition: TypeDefinition = typeQualifierDefinition.parentType
  }
  case class TypePropertyStatement(propertyDefinitionOnType: PropertyDefinitionOnType, mainTerm: Term, qualifierTerms: Seq[Term], baseStatement: Statement) extends TypeLikeStatement {
    override def typeDefinition: TypeDefinition = propertyDefinitionOnType.parentType
  }

  private def getBaseTypeStatement(statement: Statement)(implicit availableEntries: AvailableEntries): Option[TypeStatement] = {
    for {
      definedStatement <- statement.asOptionalInstanceOf[DefinedStatement]
      typeDefinition <- availableEntries.typeDefinitions.values.find(_.statementDefinition == definedStatement.definition)
      case mainTerm +: qualifierTerms <- definedStatement.components.map(_.asOptionalInstanceOf[Term]).traverseOption
    } yield TypeStatement(typeDefinition, mainTerm, qualifierTerms, None, Nil, statement, statement)
  }
  def getTypeQualifierStatement(statement: Statement)(implicit availableEntries: AvailableEntries): Option[TypeQualifierStatement] = {
    for {
      definedStatement <- statement.asOptionalInstanceOf[DefinedStatement]
      typeQualifierDefinition <- availableEntries.qualifiersByType.values.flatten.find(_.statementDefinition == definedStatement.definition)
      case mainTerm +: qualifierTerms <- definedStatement.components.map(_.asOptionalInstanceOf[Term]).traverseOption
    } yield TypeQualifierStatement(typeQualifierDefinition, mainTerm, qualifierTerms, statement)
  }
  def getTypePropertyStatement(statement: Statement)(implicit availableEntries: AvailableEntries): Option[TypePropertyStatement] = {
    for {
      definedStatement <- statement.asOptionalInstanceOf[DefinedStatement]
      propertyDefinitionOnType <- availableEntries.propertyDefinitionsByType.values.flatten.find(_.statementDefinition == definedStatement.definition)
      case mainTerm +: qualifierTerms <- definedStatement.components.map(_.asOptionalInstanceOf[Term]).traverseOption
    } yield TypePropertyStatement(propertyDefinitionOnType, mainTerm, qualifierTerms, statement)
  }
  private def getTypeStatementWithOptionalQualifier(statement: Statement)(implicit availableEntries: AvailableEntries): Option[TypeStatement] = {
    getBaseTypeStatement(statement) orElse (for {
      conjunctionDefinition <- availableEntries.conjunctionDefinitionOption
      (first, second) <- conjunctionDefinition.unapply(statement)
      baseTypeStatement <- getBaseTypeStatement(first)
      typeQualifierStatement <- getTypeQualifierStatement(second)
      if baseTypeStatement.matchesBase(typeQualifierStatement) && baseTypeStatement.qualifierTerms.isEmpty
    } yield TypeStatement(baseTypeStatement.typeDefinition, baseTypeStatement.mainTerm, typeQualifierStatement.qualifierTerms, Some(typeQualifierStatement.typeQualifierDefinition), Nil, statement, statement))
  }
  private def getTypeStatementWithProperties(statement: Statement)(implicit availableEntries: AvailableEntries): Option[TypeStatement] = {
    getTypeStatementWithOptionalQualifier(statement) orElse (for {
      conjunctionDefinition <- availableEntries.conjunctionDefinitionOption
      (first, second) <- conjunctionDefinition.unapply(statement)
      baseTypeStatement <- getTypeStatementWithProperties(first)
      typePropertyStatement <- getTypePropertyStatement(second)
      if baseTypeStatement.matchesBase(typePropertyStatement)
      if typePropertyStatement.propertyDefinitionOnType.parentTypeConditions.requiredParentQualifier.forall(baseTypeStatement.explicitQualifier.contains)
      if expectedPropertyQualifierTerms(baseTypeStatement, typePropertyStatement.propertyDefinitionOnType).contains(typePropertyStatement.qualifierTerms)
      if !baseTypeStatement.properties.exists(_.propertyDefinitionOnType == typePropertyStatement.propertyDefinitionOnType)
    } yield baseTypeStatement.copy(properties = baseTypeStatement.properties :+ typePropertyStatement, baseStatement = statement))
  }
  /**
    * The terms that a property on a type statement must be applied to: the qualifier's terms if the property requires a
    * qualifier (e.g. A and B for "surjective", which requires "from A → B"), the type's own terms if it has a default
    * qualifier, and otherwise none (e.g. for "commutative", even on a binary operation on A). Properties with a term list
    * adapter aren't matched, as their terms are only related to the type's by the adapter's templates.
    */
  private def expectedPropertyQualifierTerms(typeStatement: TypeStatement, property: PropertyDefinitionOnType): Option[Seq[Term]] = {
    val conditions = property.parentTypeConditions
    if (conditions.termListAdapter.nonEmpty) None
    else if (conditions.requiredParentQualifier.nonEmpty || typeStatement.explicitQualifier.isEmpty) Some(typeStatement.qualifierTerms)
    else Some(Nil)
  }

  def getTypeStatement(statement: Statement)(implicit availableEntries: AvailableEntries): Option[TypeStatement] = {
    getTypeStatementWithProperties(statement)
  }
  def getTypeLikeStatement(statement: Statement)(implicit availableEntries: AvailableEntries): Option[TypeLikeStatement] = {
    getTypeStatementWithOptionalQualifier(statement) orElse getTypeQualifierStatement(statement) orElse getTypePropertyStatement(statement)
  }
  def isTypeLikeStatement(statement: Statement)(implicit availableEntries: AvailableEntries): Boolean = {
    getTypeLikeStatement(statement).nonEmpty
  }

  private def getFromUnaryExpression[TExpression <: Expression : ClassTag, TDefinedExpression <: DefinedExpression[TExpression] : ClassTag, TResult](statement: TExpression, f: TExpression => Option[TResult]): Option[TResult] = {
    statement.asOptionalInstanceOf[TDefinedExpression].filter(_.boundVariableNames.isEmpty).flatMap(_.components.single).flatMap(_.asOptionalInstanceOf[TExpression]).flatMap(f)
  }
  private def getFromUnaryStatement[T](statement: Statement, f: Statement => Option[T]): Option[T] = {
    getFromUnaryExpression[Statement, DefinedStatement, T](statement, f)
  }
  private def getFromUnaryTerm[T](term: Term, f: Term => Option[T]): Option[T] = {
    getFromUnaryExpression[Term, DefinedTerm, T](term, f)
  }

  private def getFromBinaryExpression[TExpression <: Expression : ClassTag, TDefinedExpression <: DefinedExpression[TExpression] : ClassTag, TResult1, TResult2](
    statement: TExpression,
    fLeft: TExpression => Option[TResult1],
    fRight: TExpression => Option[TResult2]
  ): Option[(TResult1, TResult2)] = {
    for {
      definedExpression <- statement.asOptionalInstanceOf[TDefinedExpression]
      if definedExpression.boundVariableNames.isEmpty
      (first, second) <- definedExpression.components match {
        case Seq(first: TExpression, second: TExpression) => Some((first, second))
        case _ => None
      }
      result1 <- fLeft(first)
      result2 <- fRight(second)
    } yield (result1, result2)
  }

  private def getFromBinaryStatement[T, S](statement: Statement, f: Statement => Option[T], g: Statement => Option[S]): Option[(T, S)] = {
    getFromBinaryExpression[Statement, DefinedStatement, T, S](statement, f, g)
  }
  private def getFromBinaryTerm[T, S](term: Term, f: Term => Option[T], g: Term => Option[S]): Option[(T, S)] = {
    getFromBinaryExpression[Term, DefinedTerm, T, S](term, f, g)
  }


  def getSimpleStatementVariable(statement: Statement): Option[Int] = {
    statement.asOptionalInstanceOf[StatementVariable].filter(_.arguments.isEmpty).map(_.index)
  }
  def isSimpleStatementVariable(statement: Statement): Boolean = {
    getSimpleStatementVariable(statement).isDefined
  }
  def getWrappedSimpleStatementVariable(statement: Statement): Option[Int] = {
    getSimpleStatementVariable(statement) orElse getFromUnaryStatement(statement, getWrappedSimpleStatementVariable)
  }
  def getWrappedBinaryStatementVariables(statement: Statement): Option[(Int, Int)] = {
    getFromUnaryStatement(statement, getWrappedBinaryStatementVariables) orElse getFromBinaryStatement(statement, getWrappedSimpleStatementVariable, getWrappedSimpleStatementVariable)
  }


  def getSimpleTermVariable(term: Term): Option[Int] = {
    term.asOptionalInstanceOf[TermVariable].filter(_.arguments.isEmpty).map(_.index)
  }
  def isSimpleTermVariable(term: Term): Boolean = {
    getSimpleTermVariable(term).isDefined
  }
  def getTermConstantDefinition(term: Term): Option[TermDefinition] = {
    term.asOptionalInstanceOf[DefinedTerm].filter(_.components.isEmpty).map(_.definition)
  }
  def isTermConstant(term: Term): Boolean = {
    getTermConstantDefinition(term).isDefined
  }
  def getCombinationOfSimpleTermVariables(term: Term): Option[Seq[Int]] = {
    recurseOnTerms(term, getSimpleTermVariable)
  }
  def isCombinationOfTermConstants(t: Term): Boolean = {
    recurseOnTerms(t, getTermConstantDefinition).isDefined
  }
  def isSimpleTermVariableOrCombinationOfTermConstants(t: Term): Boolean = {
    isSimpleTermVariable(t) || isCombinationOfTermConstants(t)
  }
  def isWrappedSimpleTerm(t: Term): Boolean = {
    t.asOptionalInstanceOf[DefinedTerm].map(_.components).exists {
      case Seq(t1: Term) if isSimpleTermVariable(t1) || isTermConstant(t1) =>
        true
      case _ =>
        false
    }
  }
  def getWrappedSimpleTermVariable(term: Term): Option[Int] = {
    getSimpleTermVariable(term) orElse
      term.asOptionalInstanceOf[DefinedTerm].filter(_.boundVariableNames.isEmpty).flatMap(_.components.single).flatMap(_.asOptionalInstanceOf[Term]).flatMap(getWrappedSimpleTermVariable)
  }
  def getSingleSimpleTermVariable(term: Term): Option[Int] = {
    getSimpleTermVariable(term) orElse
      getFromUnaryTerm(term, getSingleSimpleTermVariable) orElse
      getFromBinaryTerm(term, getTermConstantDefinition, getSingleSimpleTermVariable).map(_._2)
  }

  private def recurseOnTerms[T](term: Term, f: Term => Option[T]): Option[Seq[T]] = {
    f(term).map(Seq(_)) orElse (for {
      definedTerm <- term.asOptionalInstanceOf[DefinedTerm]
      if definedTerm.boundVariableNames.isEmpty
      termComponents <- definedTerm.components.map(_.asOptionalInstanceOf[Term]).traverseOption
      innerValues <- termComponents.map(recurseOnTerms(_, f)).traverseOption.map(_.flatten)
    } yield innerValues)
  }

}
