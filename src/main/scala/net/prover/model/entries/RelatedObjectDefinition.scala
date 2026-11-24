package net.prover.model.entries

import com.fasterxml.jackson.annotation.{JsonIgnore, JsonIgnoreProperties}
import com.fasterxml.jackson.databind.annotation.JsonSerialize
import net.prover.entries.{EntryParsingContext, EntryWithContext}
import net.prover.model._
import net.prover.model.definitions.ExpressionDefinition.ComponentType
import net.prover.model.definitions.{ExpressionDefinition, StatementDefinition}
import net.prover.model.expressions.{DefinedStatement, FunctionParameter, Statement, TermVariable}
import net.prover.parsing.Parser

@JsonIgnoreProperties(Array("determiningQualifiers"))
case class RelatedObjectDefinition(
    symbol: String,
    mainVariableDefinition: SimpleVariableDefinition,
    parentTypeConditions: ParentTypeConditions,
    explicitName: Option[String],
    definingStatement: Statement)(
    // Worked out from the entries before this one, so in a separate parameter list to keep it out of equality
    val determiningQualifiers: Seq[DeterminingQualifier] = Nil)
  extends ChapterEntry.Standalone with ChapterEntry.HasOptionalExplicitName with ChapterEntry.HasStatementDefinition with ChapterEntry.HasArticle
{
  def parentType: TypeDefinition = parentTypeConditions.parentType
  override def title: String = s"Definition: ${name.capitalizeWords} for ${parentType.name.capitalizeWords}"
  def qualifiedSymbol: String = symbol + parentType.symbol.capitalize

  override def referencedEntries: Set[ChapterEntry] = definingStatement.referencedDefinitions.map(_.associatedChapterEntry) ++ parentTypeConditions.referencedEntries

  override def withSymbol(newSymbol: String): RelatedObjectDefinition = copy(symbol = newSymbol)(determiningQualifiers)
  override def withName(newName: Option[String]): ChapterEntry = copy(explicitName = newName)(determiningQualifiers)

  override def generatedInferences: Seq[Inference.FromEntry] = qualifiedVersions.flatMap(v => Seq(v.constructionInference, v.deconstructionInference))

  override def refreshDerivedContext(availableEntries: AvailableEntries): RelatedObjectDefinition = {
    val newDeterminingQualifiers = DeterminingQualifier.forType(parentType)(availableEntries)
    if (newDeterminingQualifiers == determiningQualifiers) this else copy()(newDeterminingQualifiers)
  }

  def baseFormat: Format.Explicit = Format.Explicit(s"%1 is $article %0 for %2", s"${mainVariableDefinition.name} is $article $name for ${parentType.mainVariableDefinition.name}", 3, true, true)
  def fullFormat: Format = parentType.defaultQualifier.prependFormat(baseFormat)
  def parentVariableDefinitions: Seq[SimpleVariableDefinition] = parentTypeConditions.allVariableDefinitions
  val statementDefinition: StatementDefinition = StatementDefinition.Derived(
    qualifiedSymbol,
    (mainVariableDefinition +: parentVariableDefinitions).map(_.name).map(ComponentType.TermComponent(_, Nil)),
    Some(name),
    fullFormat,
    Some(parentTypeConditions.parentConditionConstructor(definingStatement, 1)),
    this)

  /**
    * The definition restated in terms of each qualifier on the parent type that fixes a term it mentions - e.g.
    * "Definition of Identity on A". See [[ParentTypeConditions.qualifiedVersions]].
    */
  @JsonIgnore
  val qualifiedVersions: Seq[QualifiedDefinitionVersion] = {
    val allVariableDefinitions = mainVariableDefinition +: parentVariableDefinitions
    parentTypeConditions.qualifiedVersions(
      name,
      allVariableDefinitions,
      1,
      definingStatement,
      statementDefinition(allVariableDefinitions.indices.map(TermVariable(_, Nil)): _*),
      determiningQualifiers)
  }

  override val inferences: Seq[Inference.FromEntry] = statementDefinition.inferences ++
    qualifiedVersions.flatMap(v => Seq(v.constructionInference, v.deconstructionInference))

  /** For the entry page, to show usages of each qualified version - e.g. "on A" */
  @JsonSerialize
  def qualifiedInferences: Seq[QualifiedInferenceIds] = qualifiedVersions.map { v =>
    QualifiedInferenceIds(v.qualifier.qualifier.format.originalValue, v.constructionInference.id, v.deconstructionInference.id)
  }

  def condition(offset: Int): DefinedStatement = {
    statementDefinition(FunctionParameter(0, 0) +: parentVariableDefinitions.indices.map(i => TermVariable(i + offset)): _*)
  }

  override def replaceDefinitions(
    entryReplacements: Map[ChapterEntry, ChapterEntry],
    expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition],
    entryWithContext: EntryWithContext
  ): ChapterEntry = {
    RelatedObjectDefinition(
      symbol,
      mainVariableDefinition,
      parentTypeConditions.replaceDefinitions(entryReplacements, expressionDefinitionReplacements, entryWithContext.availableEntries),
      explicitName,
      definingStatement.replaceDefinitions(expressionDefinitionReplacements))(
      DeterminingQualifier.forType(entryReplacements(parentType).asInstanceOf[TypeDefinition])(entryWithContext.availableEntries))
  }

  override def serializedLines: Seq[String] = Seq(RelatedObjectDefinition.name, symbol, mainVariableDefinition.serialized, "for", parentType.symbol).mkString(" ") +:
    (parentTypeConditions.serializedFollowingLines ++
      explicitName.map(n => Seq("name", n.inParens).mkString(" ")).toSeq ++
      Seq(Seq("definition", definingStatement.serialized.inParens).mkString(" "))
    ).indent
}

object RelatedObjectDefinition extends ChapterEntryParser {
  override def name: String = "relatedObject"
  override def parser(implicit entryParsingContext: EntryParsingContext): Parser[RelatedObjectDefinition] = {
    for {
      symbol <- Parser.singleWord
      mainVariableDefinition <- SimpleVariableDefinition.parser
      parentTypeConditions <- Parser.required("for", ParentTypeConditions.parser)
      explicitName <- Parser.optional("name", Parser.allInParens)
      expressionParsingContext = parentTypeConditions.requiredParentObjects.addParametersToParsingContext(ExpressionParsingContext.forTypeDefinition(mainVariableDefinition +: parentTypeConditions.allVariableDefinitions))
      definingStatement <- Parser.required("definition", Statement.parser(expressionParsingContext).inParens)
    } yield RelatedObjectDefinition(symbol, mainVariableDefinition, parentTypeConditions, explicitName, definingStatement)(DeterminingQualifier.forType(parentTypeConditions.parentType))
  }
}
