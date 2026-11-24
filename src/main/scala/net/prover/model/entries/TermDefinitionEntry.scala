package net.prover.model.entries

import com.fasterxml.jackson.annotation.{JsonIgnore, JsonIgnoreProperties}
import com.fasterxml.jackson.databind.annotation.JsonSerialize
import net.prover.entries.{EntryParsingContext, EntryWithContext}
import net.prover.model._
import net.prover.model.definitions.ExpressionDefinition.ComponentType
import net.prover.model.definitions.{ExpressionDefinition, TermDefinition}
import net.prover.model.expressions._
import net.prover.parsing.Parser

@JsonIgnoreProperties(Array("determiningQualifiers"))
case class TermDefinitionEntry(
    baseSymbol: String,
    boundVariableNames: Seq[String],
    componentTypes: Seq[ComponentType],
    disambiguator: Option[String],
    explicitName: Option[String],
    format: Format.Basic,
    premises: Seq[Statement],
    definitionPredicate: Statement,
    shorthand: Option[String],
    attributes: Seq[String],
    disambiguatorAdders: Seq[DisambiguatorAdder],
    determiningQualifiers: Seq[DeterminingQualifier] = Nil)
  extends ExpressionDefinitionEntry
    with TypedExpressionDefinitionEntry[TermDefinitionEntry]
    with TermDefinition
    with ChapterEntry.HasDefiningStatement
{
  override def typeName: String = "Term"
  override def referencedEntries: Set[ChapterEntry] = (definingStatement.referencedDefinitions ++ premises.flatMap(_.referencedDefinitions).toSet).map(_.associatedChapterEntry) - this
  /**
    * For each premise that says one of the components is of some type (e.g. `f is a function`), the definition restated
    * for each qualifier on that type that fixes a term (of that component) appearing in the other premises or the
    * definition - e.g. "Definition of Function Application from A → B", with premises `f is a function from A → B` and
    * `a ∈ A` rather than `f is a function` and `a ∈ domain(f)`. The type premise is replaced in place by its qualified
    * form, so the premises keep their order. Each version qualifies a single premise.
    */
  @JsonIgnore
  lazy val qualifiedDefinitionInferences: Seq[(TypeQualifierDefinition, Inference.QualifiedStatementDefinition)] = {
    for {
      (typeStatement, premiseIndex, mainIndex) <- TermDefinitionEntry.getTypeStatementPremises(premises)
      if variableDefinitions.statements.isEmpty
      determiningQualifier <- determiningQualifiers
      if determiningQualifier.qualifier.parentType.statementDefinition == typeStatement.definition
      offset = variableDefinitions.terms.length
      otherStatements = premises.patch(premiseIndex, Nil, 1) :+ definingStatement
      replacedStatements <- determiningQualifier.replaceDeterminedTermsWithVariables(otherStatements, offset, mainIndex)
    } yield {
      val qualifier = determiningQualifier.qualifier
      // e.g. "f is a function from A → B", i.e. `(f is a function) ∧ (f is from A → B)`
      val typeAndQualifierStatement = qualifier.conjunctionDefinition(
        typeStatement,
        qualifier.statementDefinition((TermVariable(mainIndex, Nil) +: determiningQualifier.variableDefinitions.indices.map(i => TermVariable(offset + i, Nil))): _*))
      qualifier -> Inference.QualifiedStatementDefinition(
        name,
        qualifier.qualifier.format.originalValue,
        variableDefinitions.addSimpleTermVariables(determiningQualifier.variableDefinitions),
        replacedStatements.init.patch(premiseIndex, Seq(typeAndQualifierStatement), 0),
        replacedStatements.last)
    }
  }

  override def inferences: Seq[Inference.FromEntry] = super[TermDefinition].inferences ++ qualifiedDefinitionInferences.map(_._2)

  /** For the entry page, to show usages of each qualified definition - e.g. "from A → B" */
  @JsonSerialize
  def qualifiedInferences: Seq[QualifiedTermInferenceId] = qualifiedDefinitionInferences.map { case (qualifier, inference) =>
    QualifiedTermInferenceId(qualifier.qualifier.format.originalValue, inference.id)
  }

  override def withSymbol(newSymbol: String): TermDefinitionEntry = copy(baseSymbol = newSymbol)

  override def generatedInferences: Seq[Inference.FromEntry] = qualifiedDefinitionInferences.map(_._2)

  // Equality is already by symbol only (from TermDefinition), so the determining qualifiers aren't part of it
  override def refreshDerivedContext(availableEntries: AvailableEntries): TermDefinitionEntry = {
    val newDeterminingQualifiers = TermDefinitionEntry.getDeterminingQualifiers(premises)(availableEntries)
    if (newDeterminingQualifiers == determiningQualifiers) this else copy(determiningQualifiers = newDeterminingQualifiers)
  }
  def withDisambiguator(newDisambiguator: Option[String]): TermDefinitionEntry = copy(disambiguator = newDisambiguator)
  override def withName(newName: Option[String]): TermDefinitionEntry = copy(explicitName = newName)
  override def withShorthand(newShorthand: Option[String]): TermDefinitionEntry = copy(shorthand = newShorthand)
  override def withAttributes(newAttributes: Seq[String]): TermDefinitionEntry = copy(attributes = newAttributes)
  override def withFormat(newFormat: Format.Basic): TermDefinitionEntry = copy(format = newFormat)
  def withDisambiguatorAdders(newDisambiguatorAdders: Seq[DisambiguatorAdder]): TermDefinitionEntry = copy(disambiguatorAdders = newDisambiguatorAdders)
  override def withDefiningStatement(newDefiningStatement: Statement) = copy(definitionPredicate = newDefiningStatement)

  override def definingStatementParsingContext(implicit availableEntries: AvailableEntries) = {
    ExpressionParsingContext.forComponentTypes(componentTypes).addInitialParameter("_")
  }

  override def serializedLines: Seq[String] = Seq(s"term $baseSymbol $serializedComponents") ++
    (disambiguator.map(d => s"disambiguator $d").toSeq ++
      explicitName.map(n => s"name ($n)").toSeq ++
      format.serialized.toSeq ++
      (if (premises.nonEmpty) Seq(s"premises (${premises.map(_.serialized).mkString(", ")})") else Nil) ++
      Seq("(" + definitionPredicate.serialized + ")") ++
      shorthand.map(s => s"shorthand ($s)").toSeq ++
      Attributes.serialize(attributes).toSeq ++
      (if (disambiguatorAdders.nonEmpty) Seq("disambiguatorAdders " + disambiguatorAdders.serialized) else Nil)
    ).indent

  override def replaceDefinitions(
    entryReplacements: Map[ChapterEntry, ChapterEntry],
    expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition],
    entryWithContext: EntryWithContext
  ): TermDefinitionEntry = {
    val newPremises = premises.map(_.replaceDefinitions(expressionDefinitionReplacements))
    TermDefinitionEntry(
      baseSymbol,
      boundVariableNames,
      componentTypes,
      disambiguator,
      explicitName,
      format,
      newPremises,
      definitionPredicate.replaceDefinitions(expressionDefinitionReplacements),
      shorthand,
      attributes,
      disambiguatorAdders.map(_.replaceDefinitions(expressionDefinitionReplacements)),
      TermDefinitionEntry.getDeterminingQualifiers(newPremises)(entryWithContext.availableEntries))
  }
}

object TermDefinitionEntry extends ChapterEntryParser {
  override val name: String = "term"

  /**
    * The premises that say a component is of a type without its own qualifier (e.g. `f is a function`), each with the
    * index of the premise and of that component.
    */
  def getTypeStatementPremises(premises: Seq[Statement]): Seq[(DefinedStatement, Int, Int)] = {
    premises.zipWithIndex.collect {
      case (typeStatement @ DefinedStatement(Seq(TermVariable(componentIndex, Nil)), definition), premiseIndex)
        if definition.associatedChapterEntry.asOptionalInstanceOf[TypeDefinition].exists(t => t.defaultQualifier.isEmpty && t.statementDefinition == definition)
      => (typeStatement, premiseIndex, componentIndex)
    }
  }

  def getDeterminingQualifiers(premises: Seq[Statement])(implicit availableEntries: AvailableEntries): Seq[DeterminingQualifier] = {
    getTypeStatementPremises(premises).flatMap { case (typeStatement, _, _) =>
      typeStatement.definition.associatedChapterEntry.asOptionalInstanceOf[TypeDefinition].toSeq.flatMap(DeterminingQualifier.forType)
    }.distinct
  }

  def premisesParser(implicit context: ExpressionParsingContext): Parser[Seq[Statement]] = Parser.optional(
    "premises",
    Statement.listParser,
    Nil)

  def nameParser: Parser[Option[String]] = Parser.optional(
    "name",
    Parser.allInParens)

  override def parser(implicit entryParsingContext: EntryParsingContext): Parser[TermDefinitionEntry] = {
    for {
      baseSymbol <- Parser.singleWord
      boundVariablesAndComponentTypes <- ExpressionDefinitionEntry.boundVariablesAndComponentTypesParser
      boundVariables = boundVariablesAndComponentTypes._1
      componentTypes = boundVariablesAndComponentTypes._2
      expressionParsingContext = ExpressionParsingContext.forComponentTypes(componentTypes)
      disambiguatorOption <- Parser.optional("disambiguator", Parser.singleWord)
      name <- nameParser
      format <- Format.optionalParserForExpressionDefinition(baseSymbol, boundVariables, componentTypes)
      premises <- premisesParser(expressionParsingContext)
      definitionPredicate <- Statement.parser(expressionParsingContext.addInitialParameter("_")).inParens
      shorthand <- ExpressionDefinitionEntry.shorthandParser
      attributes <- Attributes.parser
      disambiguatorAdders <- Parser.optional("disambiguatorAdders", DisambiguatorAdder.listParser).getOrElse(Nil)
    } yield {
      TermDefinitionEntry(
        baseSymbol,
        boundVariables,
        componentTypes,
        disambiguatorOption,
        name,
        format,
        premises,
        definitionPredicate,
        shorthand,
        attributes,
        disambiguatorAdders,
        getDeterminingQualifiers(premises)(entryParsingContext.availableEntries))
    }
  }
}


/** A qualified term definition inference, as sent to the entry page. `description` is e.g. "from A → B". */
case class QualifiedTermInferenceId(description: String, inferenceId: String)
