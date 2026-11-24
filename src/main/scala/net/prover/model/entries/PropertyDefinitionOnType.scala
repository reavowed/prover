package net.prover.model.entries

import com.fasterxml.jackson.annotation.{JsonIgnore, JsonIgnoreProperties}
import com.fasterxml.jackson.databind.annotation.JsonSerialize
import net.prover.entries.{EntryParsingContext, EntryWithContext}
import net.prover.model._
import net.prover.model.definitions.ExpressionDefinition.ComponentType
import net.prover.model.definitions.ExpressionDefinition.ComponentType.TermComponent
import net.prover.model.definitions._
import net.prover.model.expressions.{Statement, TermVariable}
import net.prover.parsing.Parser

@JsonIgnoreProperties(Array("determiningQualifiers"))
case class PropertyDefinitionOnType(
    symbol: String,
    parentTypeConditions: ParentTypeConditions,
    explicitName: Option[String],
    definingStatement: Statement)(
    // Worked out from the entries before this one, so in a separate parameter list to keep it out of equality
    val determiningQualifiers: Seq[DeterminingQualifier] = Nil)
  extends ChapterEntry.Standalone with ChapterEntry.HasOptionalExplicitName with ChapterEntry.HasStatementDefinition
{
  def parentType = parentTypeConditions.parentType

  override def title: String = s"Definition: ${name.capitalizeWords} ${parentType.name.capitalizeWords}"
  def qualifiedSymbol: String = symbol + parentType.symbol.capitalize

  override def referencedEntries: Set[ChapterEntry] = definingStatement.referencedDefinitions.map(_.associatedChapterEntry) ++ parentTypeConditions.referencedEntries

  override def withSymbol(newSymbol: String): PropertyDefinitionOnType = copy(symbol = newSymbol)(determiningQualifiers)
  override def withName(newName: Option[String]): PropertyDefinitionOnType = copy(explicitName = newName)(determiningQualifiers)

  override def generatedInferences: Seq[Inference.FromEntry] = qualifiedVersions.flatMap(v => Seq(v.constructionInference, v.deconstructionInference))

  override def refreshDerivedContext(availableEntries: AvailableEntries): PropertyDefinitionOnType = {
    val newDeterminingQualifiers = DeterminingQualifier.forType(parentType)(availableEntries)
    if (newDeterminingQualifiers == determiningQualifiers) this else copy()(newDeterminingQualifiers)
  }

  def baseFormat = Format.Explicit(s"%1 is %0", s"${parentType.mainVariableDefinition.name} is $name", 2, true, true)
  def fullFormat = parentType.defaultQualifier.prependFormat(baseFormat)

  val allVariableDefinitions: Seq[SimpleVariableDefinition] = parentTypeConditions.allVariableDefinitions
  val allVariableNames: Seq[String] = allVariableDefinitions.map(_.name)
  def allComponents: Seq[TermComponent] = allVariableNames.map(ComponentType.TermComponent(_, Nil))

  val statementDefinition: StatementDefinition = StatementDefinition.Derived(
    qualifiedSymbol,
    allComponents,
    Some(name),
    fullFormat,
    Some(parentTypeConditions.parentConditionConstructor(definingStatement, 0)),
    this)

  private def propertyStatement: Statement = statementDefinition(allVariableDefinitions.indices.map(TermVariable(_, Nil)): _*)

  /** The qualifier on its own, e.g. "∘ is on A". */
  private def qualifierStatement(determiningQualifier: DeterminingQualifier): Statement = {
    val offset = allVariableDefinitions.length
    determiningQualifier.qualifier.statementDefinition((TermVariable(0, Nil) +: determiningQualifier.variableDefinitions.indices.map(i => TermVariable(offset + i, Nil))): _*)
  }

  /**
    * The usual form of the qualifier in proofs, e.g. "∘ is a binary operation on A", i.e.
    * `(∘ is a binary operation) ∧ (∘ is on A)`. Qualified versions are only generated when there are no other parent
    * conditions, so this covers the whole parent condition of the bare definition.
    */
  private def parentTypeAndQualifierStatement(determiningQualifier: DeterminingQualifier): Statement = {
    parentTypeConditions.conjunctionDefinition(parentType.statementDefinition(TermVariable(0, Nil)), qualifierStatement(determiningQualifier))
  }

  /**
    * For each qualifier on the parent type that fixes a term appearing in the definition, the definition restated with
    * that term replaced by the qualifier's variable - e.g. `∀ a ∈ A ∀ b ∈ A ...` for commutativity, rather than
    * `∀ a ∈ baseSet(∘) ∀ b ∈ baseSet(∘) ...`. Not yet supported for properties with other parent conditions.
    */
  @JsonIgnore
  val qualifiedVersions: Seq[QualifiedPropertyDefinition] = {
    val hasOtherParentConditions = parentTypeConditions.requiredParentQualifier.nonEmpty ||
      parentTypeConditions.requiredParentObjects.nonEmpty ||
      parentTypeConditions.qualifierVariableDefinitions.nonEmpty
    if (hasOtherParentConditions) Nil else for {
      determiningQualifier <- determiningQualifiers
      qualifiedDefiningStatement <- determiningQualifier.replaceDeterminedTermsWithVariables(definingStatement, allVariableDefinitions.length)
    } yield {
      def qualifiedInference(premises: Seq[Statement], conclusion: Statement): Inference.QualifiedStatementDefinition = {
        val variableDefinitions = VariableDefinitions.empty.addSimpleTermVariables(allVariableDefinitions ++ determiningQualifier.variableDefinitions)
        // e.g. "Definition of Commutative on A"
        Inference.QualifiedStatementDefinition(name, determiningQualifier.qualifier.qualifier.format.originalValue, variableDefinitions, premises, conclusion)
      }
      QualifiedPropertyDefinition(
        determiningQualifier.qualifier,
        qualifiedDefiningStatement,
        // `∘ is a binary operation on A, ∀ a ∈ A ∀ b ∈ A ... ⊢ ∘ is commutative`
        qualifiedInference(Seq(parentTypeAndQualifierStatement(determiningQualifier), qualifiedDefiningStatement), propertyStatement),
        // `∘ is a commutative binary operation on A ⊢ ∀ a ∈ A ∀ b ∈ A ...`
        qualifiedInference(
          Seq(parentTypeConditions.conjunctionDefinition(parentTypeAndQualifierStatement(determiningQualifier), propertyStatement)),
          qualifiedDefiningStatement))
    }
  }

  override val inferences: Seq[Inference.FromEntry] = statementDefinition.inferences ++
    qualifiedVersions.flatMap(v => Seq(v.constructionInference, v.deconstructionInference))

  /** For the entry page, to show usages of each qualified version - e.g. "on A" */
  @JsonSerialize
  def qualifiedInferences: Seq[QualifiedInferenceIds] = qualifiedVersions.map { v =>
    QualifiedInferenceIds(v.qualifier.qualifier.format.originalValue, v.constructionInference.id, v.deconstructionInference.id)
  }

  override def serializedLines: Seq[String] = Seq("property", symbol, "on", parentType.symbol).mkString(" ") +:
    (parentTypeConditions.serializedFollowingLines ++
      explicitName.map(n => Seq("name", n.inParens).mkString(" ")).toSeq ++
      Seq(Seq("definition", definingStatement.serialized.inParens).mkString(" "))
    ).indent

  override def replaceDefinitions(
    entryReplacements: Map[ChapterEntry, ChapterEntry],
    expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition],
    entryWithContext: EntryWithContext
  ): PropertyDefinitionOnType = {
    PropertyDefinitionOnType(
      symbol,
      parentTypeConditions.replaceDefinitions(entryReplacements, expressionDefinitionReplacements, entryWithContext.availableEntries),
      explicitName,
      definingStatement.replaceDefinitions(expressionDefinitionReplacements))(
      DeterminingQualifier.forType(entryReplacements(parentType).asInstanceOf[TypeDefinition])(entryWithContext.availableEntries))
  }
}

object PropertyDefinitionOnType extends ChapterEntryParser {
  override def name: String = "property"
  override def parser(implicit entryParsingContext: EntryParsingContext): Parser[PropertyDefinitionOnType] = {
    for {
      symbol <- Parser.singleWord
      parentTypeConditions <- Parser.required("on", ParentTypeConditions.parser)
      explicitName <- Parser.optional("name", Parser.allInParens)
      expressionParsingContext = parentTypeConditions.requiredParentObjects.addParametersToParsingContext(ExpressionParsingContext.forTypeDefinition(parentTypeConditions.allVariableDefinitions))
      definingStatement <- Parser.required("definition", Statement.parser(expressionParsingContext).inParens)
    } yield PropertyDefinitionOnType(symbol, parentTypeConditions, explicitName, definingStatement)(DeterminingQualifier.forType(parentTypeConditions.parentType))
  }
}

/**
  * A property definition restated in terms of a qualifier's variable, with its construction
  * (`∘ is a binary operation on A, qualified definition ⊢ ∘ is commutative`) and deconstruction
  * (`∘ is a commutative binary operation on A ⊢ qualified definition`).
  */
case class QualifiedPropertyDefinition(
  qualifier: TypeQualifierDefinition,
  definingStatement: Statement,
  constructionInference: Inference.QualifiedStatementDefinition,
  deconstructionInference: Inference.QualifiedStatementDefinition)

/**
  * The inferences generated for a definition restated in terms of a qualifier, as sent to the entry page.
  * `description` follows "Construction" / "Deconstruction" in the page's headings, e.g. "on A".
  */
case class QualifiedInferenceIds(description: String, constructionInferenceId: String, deconstructionInferenceId: String)
