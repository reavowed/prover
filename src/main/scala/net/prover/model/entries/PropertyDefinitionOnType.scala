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

import scala.util.Try

@JsonIgnoreProperties(Array("determiningQualifiers"))
case class PropertyDefinitionOnType(
    symbol: String,
    parentTypeConditions: ParentTypeConditions,
    explicitName: Option[String],
    definingStatement: Statement)(
    // Worked out from the entries before this one, so in a separate parameter list to keep it out of equality
    val determiningQualifiers: Seq[DeterminingQualifier] = Nil)
  extends ChapterEntry.Standalone
    with ChapterEntry.HasOptionalExplicitName
    with ChapterEntry.HasStatementDefinition
    with ChapterEntry.HasJustifications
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
    val newParentTypeConditions = parentTypeConditions.updateJustificationInferenceSummaries(availableEntries)
    if (newDeterminingQualifiers == determiningQualifiers && (newParentTypeConditions eq parentTypeConditions))
      this
    else
      copy(parentTypeConditions = newParentTypeConditions)(newDeterminingQualifiers)
  }

  @JsonIgnore
  override def justifications: Seq[Justification] = parentTypeConditions.justifications
  override def validateDefinition(implicit availableEntries: AvailableEntries): Try[Unit] = parentTypeConditions.validateParentObjects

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
    parentTypeConditions.singleStatementDefinition(definingStatement, 0),
    this,
    Some(parentTypeConditions.definitionalComplexity(definingStatement, 0)))

  /** The definition in terms of parent objects, if there are any. See [[ParentTypeConditions.parentObjectsDefinition]]. */
  @JsonIgnore
  val parentObjectsDefinition: Option[ParentObjectsDefinition] = parentTypeConditions.parentObjectsDefinition(
    name,
    allVariableDefinitions,
    0,
    definingStatement,
    statementDefinition(allVariableDefinitions.indices.map(TermVariable(_, Nil)): _*))

  /**
    * The definition restated in terms of each qualifier on the parent type that fixes a term it mentions - e.g.
    * "Definition of Commutative on A". See [[ParentTypeConditions.qualifiedVersions]].
    */
  @JsonIgnore
  val qualifiedVersions: Seq[QualifiedDefinitionVersion] = parentTypeConditions.qualifiedVersions(
    name,
    allVariableDefinitions,
    0,
    definingStatement,
    statementDefinition(allVariableDefinitions.indices.map(TermVariable(_, Nil)): _*),
    determiningQualifiers)

  override val inferences: Seq[Inference.FromEntry] = statementDefinition.inferences ++
    parentObjectsDefinition.toSeq.flatMap(_.inferences) ++
    qualifiedVersions.flatMap(v => Seq(v.constructionInference, v.deconstructionInference))

  /** For the entry page, to show usages of the definition in terms of parent objects - e.g. "with Identity" */
  @JsonSerialize
  def parentObjectsInferences: Option[QualifiedInferenceIds] = parentObjectsDefinition.map { d =>
    QualifiedInferenceIds(d.description, d.constructionInference.id, d.deconstructionInference.id)
  }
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
  * The inferences generated for a definition restated in terms of a qualifier, as sent to the entry page.
  * `description` follows "Construction" / "Deconstruction" in the page's headings, e.g. "on A".
  */
case class QualifiedInferenceIds(description: String, constructionInferenceId: String, deconstructionInferenceId: String)
