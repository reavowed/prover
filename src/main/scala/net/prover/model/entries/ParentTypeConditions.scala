package net.prover.model.entries

import net.prover.model.definitions.{ExpressionDefinition, TermListAdapter}
import net.prover.model.expressions.{Statement, TermVariable}
import net.prover.model.proof.SubstitutionContext
import net.prover.model.*
import net.prover.parsing.{KnownWordParser, Parser}
import net.prover.proving.structure.definitions.ConjunctionDefinition

import scala.util.{Failure, Success, Try}

case class ParentTypeConditions(
    parentType: TypeDefinition,
    requiredParentQualifier: Option[TypeQualifierDefinition],
    requiredParentObjects: Option[RequiredParentObjects],
    termListAdapter: Option[TermListAdapter],
    conjunctionDefinition: ConjunctionDefinition)
{
  val qualifierVariableDefinitions: Seq[SimpleVariableDefinition] = termListAdapter match {
    case Some(adapter) =>
      adapter.variableDefinitions
    case None =>
      requiredParentQualifier match {
        case Some(qualifier) =>
          qualifier.qualifier.variableDefinitions
        case None =>
          parentType.defaultQualifier.variableDefinitions
      }
  }

  /**
    * States that the parent is of the parent type, with the required qualifier if there is one. The parent's main
    * variable is at index `offset`, followed by its qualifier variables.
    */
  def parentCondition(offset: Int): Statement = {
    val mainTerm = TermVariable(offset, Nil)
    val variables = qualifierVariableDefinitions.indices.map(i => TermVariable(offset + i + 1, Nil))
    val qualifierTerms = termListAdapter match {
      case Some(adapter) => adapter.templates.map(_.specify(variables)(SubstitutionContext.outsideProof).get)
      case None => variables
    }
    requiredParentQualifier match {
      case Some(qualifier) =>
        val parentStatement = parentType.statementDefinition(mainTerm)
        val qualifierStatement = qualifier.statementDefinition(mainTerm +: qualifierTerms: _*)
        conjunctionDefinition(parentStatement, qualifierStatement)
      case None =>
        parentType.statementDefinition(mainTerm +: qualifierTerms: _*)
    }
  }

  /**
    * The whole definition of an entry with these conditions, as a single statement - e.g. `∘ is a binary operation ∧ ∀ a
    * ∀ b ...` for commutativity. There isn't one if the definition is in terms of any parent objects, in which case the
    * entry is instead defined by [[parentObjectsDefinition]].
    */
  def singleStatementDefinition(definingStatement: Statement, mainIndex: Int): Option[Statement] = {
    Option.when(requiredParentObjects.isEmpty)(conjunctionDefinition(parentCondition(mainIndex), definingStatement))
  }

  /** The complexity of an entry's definition, whether or not it's a single statement. */
  def definitionalComplexity(definingStatement: Statement, mainIndex: Int): Int = {
    conjunctionDefinition(parentCondition(mainIndex), definingStatement).definitionalComplexity
  }

  /** The variables for the parent objects, which come after the entry's own `numberOfVariables` variables. */
  private def parentObjectTerms(numberOfVariables: Int): Seq[TermVariable] = {
    requiredParentObjects.objectDefinitions.indices.map(i => TermVariable(numberOfVariables + i, Nil))
  }
  /** States what each parent object is, e.g. `e is an identity for ∘`. */
  private def parentObjectConditions(numberOfVariables: Int, mainIndex: Int): Seq[Statement] = {
    requiredParentObjects.objectDefinitions.zip(parentObjectTerms(numberOfVariables)).map { case (d, term) => d.condition(term, mainIndex) }
  }
  private def definingStatementWithParentObjects(definingStatement: Statement, numberOfVariables: Int): Statement = {
    requiredParentObjects.map(_.specifyDefiningStatement(definingStatement, parentObjectTerms(numberOfVariables))).getOrElse(definingStatement)
  }

  /**
    * The definition of a property or related object in terms of parent objects, e.g. for invertibility:
    *  - construction: `∘ is a binary operation, e is an identity for ∘, ∀ a ∃ b (a ∘ b = e ...) ⊢ ∘ is invertible`
    *  - deconstruction: `∘ is invertible, e is an identity for ∘ ⊢ ∀ a ∃ b (a ∘ b = e ...)`
    * As they can be applied with different objects, these are only consistent because the objects are unique, which is
    * what the justifications prove. The parameters are as for [[qualifiedVersions]].
    */
  def parentObjectsDefinition(
    name: String,
    variableDefinitions: Seq[SimpleVariableDefinition],
    mainIndex: Int,
    definingStatement: Statement,
    ownStatement: Statement
  ): Option[ParentObjectsDefinition] = {
    requiredParentObjects.map { parentObjects =>
      val objectConditions = parentObjectConditions(variableDefinitions.length, mainIndex)
      val specifiedDefiningStatement = definingStatementWithParentObjects(definingStatement, variableDefinitions.length)
      def inference(premises: Seq[Statement], conclusion: Statement): Inference.DefinitionWithParentObjects = {
        val allVariableDefinitions = VariableDefinitions.empty.addSimpleTermVariables(variableDefinitions ++ parentObjects.objectDefinitions.map(_.mainVariableDefinition))
        Inference.DefinitionWithParentObjects(name, allVariableDefinitions, premises, conclusion)
      }
      ParentObjectsDefinition(
        "with " + parentObjects.objectDefinitions.map(_.name.capitalizeWords).mkString(" and "),
        inference((parentCondition(mainIndex) +: objectConditions) :+ specifiedDefiningStatement, ownStatement),
        // The entry's own statement is first, as the premise that the deconstruction is applied to
        inference(ownStatement +: objectConditions, specifiedDefiningStatement))
    }
  }

  /** What has to be proved in order to define something with these conditions in terms of the given object. */
  def uniquenessRequirement(objectDefinition: RelatedObjectDefinition): UniquenessRequirement = {
    val first = TermVariable(allVariableDefinitions.length, Nil)
    val second = TermVariable(allVariableDefinitions.length + 1, Nil)
    UniquenessRequirement(
      objectDefinition.name,
      Seq(parentCondition(0), objectDefinition.condition(first, 0), objectDefinition.condition(second, 0)),
      first,
      second)
  }

  // An object's condition is stated using the variables here, so any qualifier variables it has must mean the same thing
  private def checkObjectHasSameQualifier(objectDefinition: RelatedObjectDefinition): Try[Unit] = {
    val objectConditions = objectDefinition.parentTypeConditions
    val hasSameQualifier = objectConditions.parentType == parentType && (
      objectConditions.qualifierVariableDefinitions.isEmpty ||
        (objectConditions.requiredParentQualifier == requiredParentQualifier && objectConditions.termListAdapter.isEmpty && termListAdapter.isEmpty))
    if (hasSameQualifier)
      Success(())
    else
      Failure(new Exception(s"The ${objectDefinition.name} of a ${parentType.name} can only be used in a definition with the same parent qualifier"))
  }

  /**
    * Adds parent objects to these conditions, given a function to get the justification for each one's uniqueness from
    * its index and what's required of it.
    */
  def withParentObjects(
    objectDefinitions: Seq[RelatedObjectDefinition])(
    getJustification: (Int, JustificationRequirement) => Try[Justification]
  ): Try[ParentTypeConditions] = {
    objectDefinitions.zipWithIndex.map { case (objectDefinition, index) =>
      for {
        _ <- checkObjectHasSameQualifier(objectDefinition)
        justification <- getJustification(index, uniquenessRequirement(objectDefinition))
      } yield RequiredParentObject(objectDefinition, justification)
    }.traverseTry.map { objects =>
      copy(requiredParentObjects = Option.when(objects.nonEmpty)(RequiredParentObjects(objects)))
    }
  }

  def justifications: Seq[Justification] = requiredParentObjects.toSeq.flatMap(_.justifications)

  /** Checks that the parent objects are still justified, given the entries before this one. */
  def validateParentObjects(implicit availableEntries: AvailableEntries): Try[Unit] = {
    requiredParentObjects.toSeq.flatMap(_.objects).map { parentObject =>
      checkObjectHasSameQualifier(parentObject.definition)
        .flatMap(_ => parentObject.justification.validate(uniquenessRequirement(parentObject.definition)))
    }.traverseTry.map(_ => ())
  }

  /** Returns this same object if nothing has changed. */
  def updateJustificationInferenceSummaries(availableEntries: AvailableEntries): ParentTypeConditions = {
    requiredParentObjects match {
      case Some(parentObjects) =>
        val newParentObjects = parentObjects.updateJustificationInferenceSummaries(availableEntries)
        if (newParentObjects eq parentObjects) this else copy(requiredParentObjects = Some(newParentObjects))
      case None =>
        this
    }
  }

  val allVariableDefinitions: Seq[SimpleVariableDefinition] = parentType.mainVariableDefinition +: qualifierVariableDefinitions

  def referencedEntries: Set[ChapterEntry] = Set(parentType, conjunctionDefinition.referencedEntry) ++
    requiredParentQualifier.toSet ++
    requiredParentObjects.toSet[RequiredParentObjects].flatMap(_.referencedEntries) ++
    termListAdapter.toSet[TermListAdapter].flatMap(_.referencedEntries)

  def replaceDefinitions(
    entryReplacements: Map[ChapterEntry, ChapterEntry],
    expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition],
    availableEntries: AvailableEntries
  ): ParentTypeConditions = {
    ParentTypeConditions(
      entryReplacements(parentType).asInstanceOf[TypeDefinition],
      requiredParentQualifier.map(q => entryReplacements(q).asInstanceOf[TypeQualifierDefinition]),
      requiredParentObjects.map(_.replaceDefinitions(entryReplacements, expressionDefinitionReplacements, availableEntries)),
      termListAdapter.map(_.replaceDefinitions(expressionDefinitionReplacements)),
      availableEntries.requiredConjunctionDefinition)
  }

  /**
    * The definition of a property or related object with these conditions, restated for each qualifier on the parent
    * type that fixes a term it mentions, with that term replaced by the qualifier's variable - e.g. `∀ a ∈ A ∀ b ∈ A
    * ...` for commutativity, rather than `∀ a ∈ baseSet(∘) ∀ b ∈ baseSet(∘) ...`. Not yet supported if the parent
    * needs a particular qualifier, or the parent type has qualifier variables of its own.
    *
    * @param name The entry's name, e.g. "commutative", giving "Definition of Commutative on A".
    * @param variableDefinitions The entry's variables, which its statement takes in order.
    * @param mainIndex The index of the parent's main variable among the entry's variables - 0 for a property, and 1 for
    *                  a related object, which comes first.
    * @param definingStatement The entry's defining statement, without the parent conditions.
    * @param ownStatement The entry's statement, e.g. `∘ is commutative` or `e is an identity for ∘`.
    */
  def qualifiedVersions(
    name: String,
    variableDefinitions: Seq[SimpleVariableDefinition],
    mainIndex: Int,
    definingStatement: Statement,
    ownStatement: Statement,
    determiningQualifiers: Seq[DeterminingQualifier]
  ): Seq[QualifiedDefinitionVersion] = {
    if (requiredParentQualifier.nonEmpty || qualifierVariableDefinitions.nonEmpty) Nil else {
      // The parent objects' variables come before the qualifier's
      val variableDefinitionsWithObjects = variableDefinitions ++ requiredParentObjects.objectDefinitions.map(_.mainVariableDefinition)
      val offset = variableDefinitionsWithObjects.length
      val objectConditions = parentObjectConditions(variableDefinitions.length, mainIndex)
      val mainTerm = TermVariable(mainIndex, Nil)
      val restatedDefinition = definingStatementWithParentObjects(definingStatement, variableDefinitions.length)
      for {
        determiningQualifier <- determiningQualifiers
        qualifiedDefiningStatement <- determiningQualifier.replaceDeterminedTermsWithVariables(Seq(restatedDefinition), offset, mainIndex).map(_.head)
      } yield {
        // e.g. "∘ is on A"
        val qualifierStatement = determiningQualifier.qualifier.statementDefinition(
          mainTerm +: determiningQualifier.variableDefinitions.indices.map(i => TermVariable(offset + i, Nil)): _*)
        // The usual form of the qualifier in proofs, e.g. "∘ is a binary operation on A", i.e.
        // `(∘ is a binary operation) ∧ (∘ is on A)`. As the parent type has no qualifier variables and no particular
        // qualifier is required, this together with the restated definition covers the bare definition.
        val parentTypeAndQualifierStatement = conjunctionDefinition(parentType.statementDefinition(mainTerm), qualifierStatement)
        def qualifiedInference(premises: Seq[Statement], conclusion: Statement): Inference.QualifiedStatementDefinition = {
          val allVariableDefinitions = VariableDefinitions.empty.addSimpleTermVariables(variableDefinitionsWithObjects ++ determiningQualifier.variableDefinitions)
          // e.g. "Definition of Commutative on A"
          Inference.QualifiedStatementDefinition(name, determiningQualifier.qualifier.qualifier.format.originalValue, allVariableDefinitions, premises, conclusion)
        }
        QualifiedDefinitionVersion(
          determiningQualifier.qualifier,
          qualifiedDefiningStatement,
          // `∘ is a binary operation on A, ∀ a ∈ A ∀ b ∈ A ... ⊢ ∘ is commutative`, or with parent objects
          // `∘ is a binary operation on A, e is an identity for ∘, ∀ a ∈ A ∃ b ∈ A ... ⊢ ∘ is invertible`
          qualifiedInference((parentTypeAndQualifierStatement +: objectConditions) :+ qualifiedDefiningStatement, ownStatement),
          if (objectConditions.isEmpty)
            // `∘ is a commutative binary operation on A ⊢ ∀ a ∈ A ∀ b ∈ A ...`
            qualifiedInference(Seq(conjunctionDefinition(parentTypeAndQualifierStatement, ownStatement)), qualifiedDefiningStatement)
          else
            // `∘ is invertible, ∘ is a binary operation on A, e is an identity for ∘ ⊢ ∀ a ∈ A ∃ b ∈ A ...`, with the
            // entry's own statement first, as the premise that the deconstruction is applied to
            qualifiedInference(Seq(ownStatement, parentTypeAndQualifierStatement) ++ objectConditions, qualifiedDefiningStatement))
      }
    }
  }

  def serializedFollowingLines: Seq[String] = requiredParentQualifier.map(q => Seq("parentQualifier", q.symbol).mkString(" ")).toSeq ++
    requiredParentObjects.toSeq.flatMap(_.serializedLines) ++
    termListAdapter.map(a => Seq("termListAdapter", a.serialized).mkString(" ")).toSeq
}

object ParentTypeConditions {
  def parser(implicit context: AvailableEntries): Parser[ParentTypeConditions] = {
    for {
      parentType <- context.typeDefinitionParser
      requiredParentQualifier <- KnownWordParser("parentQualifier")(context.typeQualifierParser(parentType)).optional
      objectSymbols <- Parser.optional("parentObjects", Parser.wordsInParens).map(_.getOrElse(Nil))
      justificationIds <- Parser.optional("justification", Parser.wordsInParens).whileDefined
      termListAdapter <- Parser.optional("termListAdapter", TermListAdapter.parser)
    } yield {
      def fail(message: String) = throw new Exception(s"Invalid definition on type '${parentType.symbol}': $message")
      val conjunctionDefinition = context.conjunctionDefinitionOption.getOrElse(throw new Exception("Cannot create parent type condition without conjunction"))
      val objectDefinitions = objectSymbols.map { symbol =>
        context.relatedObjectsByType.getOrElse(parentType.symbol, Nil).find(_.symbol == symbol).getOrElse(fail(s"unrecognised object '$symbol'"))
      }
      if (justificationIds.length != objectDefinitions.length) {
        fail(s"expected a justification for each of ${objectDefinitions.length} parent objects, but ${justificationIds.length} were given")
      }
      ParentTypeConditions(parentType, requiredParentQualifier, None, termListAdapter, conjunctionDefinition)
        .withParentObjects(objectDefinitions) { (index, requirement) => Justification.fromSerializedIds(justificationIds(index), requirement) }
        .recover(e => fail(e.getMessage))
        .get
    }
  }
}

/** The definition of an entry in terms of parent objects. See [[ParentTypeConditions.parentObjectsDefinition]]. */
case class ParentObjectsDefinition(
  description: String,
  constructionInference: Inference.DefinitionWithParentObjects,
  deconstructionInference: Inference.DefinitionWithParentObjects)
{
  def inferences: Seq[Inference.FromEntry] = Seq(constructionInference, deconstructionInference)
}

/**
  * A property or related object definition restated in terms of a qualifier's variable, with its construction
  * (`∘ is a binary operation on A, qualified definition ⊢ ∘ is commutative`) and deconstruction
  * (`∘ is a commutative binary operation on A ⊢ qualified definition`). See [[ParentTypeConditions.qualifiedVersions]].
  */
case class QualifiedDefinitionVersion(
  qualifier: TypeQualifierDefinition,
  definingStatement: Statement,
  constructionInference: Inference.QualifiedStatementDefinition,
  deconstructionInference: Inference.QualifiedStatementDefinition)
