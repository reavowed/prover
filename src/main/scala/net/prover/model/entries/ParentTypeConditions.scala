package net.prover.model.entries

import net.prover.model.definitions.{ExpressionDefinition, TermListAdapter}
import net.prover.model.expressions.{Statement, TermVariable}
import net.prover.model.proof.SubstitutionContext
import net.prover.model.{AvailableEntries, Inference, SimpleVariableDefinition, VariableDefinitions}
import net.prover.parsing.{KnownWordParser, Parser}
import net.prover.proving.structure.definitions.ConjunctionDefinition

case class ParentTypeConditions(
    parentType: TypeDefinition,
    requiredParentQualifier: Option[TypeQualifierDefinition],
    requiredParentObjects: Option[RequiredParentObjects],
    termListAdapter: Option[TermListAdapter],
    conjunctionDefinition: ConjunctionDefinition)
{
  val (parentConditionConstructor, qualifierVariableDefinitions) = {
    def mainTerm(offset: Int) = TermVariable(offset, Nil)
    val (qualifierTerms, qualifierVariableDefinitions) = termListAdapter match {
      case Some(adapter) =>
        (
          (offset: Int) =>
            adapter.templates.map(_.specify(adapter.variableDefinitions.indices.map(i => TermVariable(offset + i + 1, Nil)))(SubstitutionContext.outsideProof).get),
          adapter.variableDefinitions)
      case None =>
        val variableDefinitions = requiredParentQualifier match {
          case Some(qualifier) =>
            qualifier.qualifier.variableDefinitions
          case None =>
            parentType.defaultQualifier.variableDefinitions
        }
        ((offset: Int) => variableDefinitions.indices.map(i => TermVariable(offset + i + 1, Nil)), variableDefinitions)
    }
    def qualifierCondition(offset: Int) = requiredParentQualifier match {
      case Some(qualifier) =>
        val parentStatement = parentType.statementDefinition(mainTerm(offset))
        val qualifierStatement = qualifier.statementDefinition(mainTerm(offset) +: qualifierTerms(offset): _*)
        conjunctionDefinition(parentStatement, qualifierStatement)
      case None =>
        parentType.statementDefinition(mainTerm(offset) +: qualifierTerms(offset): _*)
    }
    ((statement: Statement, offset: Int) => conjunctionDefinition(qualifierCondition(offset), parentObjectsConstructor(statement, offset)), qualifierVariableDefinitions)
  }

  /**
    * The part of the definition of an entry with these conditions that follows the parent type and qualifier: the
    * defining statement, with the existence of any parent objects and the statement in terms of them - e.g. for
    * invertibility, `∃! e (e is an identity for ∘) ∧ ∀ e (e is an identity for ∘ → ...)`. The parent's main variable is
    * at index `offset`.
    */
  private def parentObjectsConstructor(statement: Statement, offset: Int): Statement = {
    requiredParentObjects.map(_.conditionConstructor(conjunctionDefinition, offset)(statement)).getOrElse(statement)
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
      requiredParentObjects.map(_.replaceDefinitions(entryReplacements, availableEntries)),
      termListAdapter.map(_.replaceDefinitions(expressionDefinitionReplacements)),
      availableEntries.conjunctionDefinitionOption.get)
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
      val offset = variableDefinitions.length
      val mainTerm = TermVariable(mainIndex, Nil)
      val restatedDefinition = parentObjectsConstructor(definingStatement, mainIndex)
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
          val allVariableDefinitions = VariableDefinitions.empty.addSimpleTermVariables(variableDefinitions ++ determiningQualifier.variableDefinitions)
          // e.g. "Definition of Commutative on A"
          Inference.QualifiedStatementDefinition(name, determiningQualifier.qualifier.qualifier.format.originalValue, allVariableDefinitions, premises, conclusion)
        }
        QualifiedDefinitionVersion(
          determiningQualifier.qualifier,
          qualifiedDefiningStatement,
          // `∘ is a binary operation on A, ∀ a ∈ A ∀ b ∈ A ... ⊢ ∘ is commutative`
          qualifiedInference(Seq(parentTypeAndQualifierStatement, qualifiedDefiningStatement), ownStatement),
          // `∘ is a commutative binary operation on A ⊢ ∀ a ∈ A ∀ b ∈ A ...`
          qualifiedInference(Seq(conjunctionDefinition(parentTypeAndQualifierStatement, ownStatement)), qualifiedDefiningStatement))
      }
    }
  }

  def serializedFollowingLines: Seq[String] = requiredParentQualifier.map(q => Seq("parentQualifier", q.symbol).mkString(" ")).toSeq ++
    requiredParentObjects.map(_.serialized).toSeq ++
    termListAdapter.map(a => Seq("termListAdapter", a.serialized).mkString(" ")).toSeq
}

object ParentTypeConditions {
  def parser(implicit context: AvailableEntries): Parser[ParentTypeConditions] = {
    for {
      parentType <- context.typeDefinitionParser
      requiredParentQualifier <- KnownWordParser("parentQualifier")(context.typeQualifierParser(parentType)).optional
      requiredParentObjects <- RequiredParentObjects.parser(parentType)
      termListAdapter <- Parser.optional("termListAdapter", TermListAdapter.parser)
      conjunctionDefinition = context.conjunctionDefinitionOption.getOrElse(throw new Exception("Cannot create parent type condition without conjunction"))
    } yield ParentTypeConditions(parentType, requiredParentQualifier, requiredParentObjects, termListAdapter, conjunctionDefinition)
  }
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
