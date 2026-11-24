package net.prover.model.entries

import com.fasterxml.jackson.annotation.{JsonIgnore, JsonIgnoreProperties}
import com.fasterxml.jackson.databind.annotation.JsonSerialize
import net.prover.entries.{EntryParsingContext, EntryWithContext}
import net.prover.model._
import net.prover.model.definitions.ExpressionDefinition.ComponentType
import net.prover.model.definitions.ExpressionDefinition.ComponentType.TermComponent
import net.prover.model.definitions.{ExpressionDefinition, Qualifier, StatementDefinition}
import net.prover.model.expressions.{Statement, Term, TermVariable}
import net.prover.parsing.Parser
import net.prover.proving.structure.definitions.ConjunctionDefinition

@JsonIgnoreProperties(Array("equalityDefinition"))
case class TypeQualifierDefinition(
    symbol: String,
    parentType: TypeDefinition,
    qualifier: Qualifier,
    explicitName: Option[String],
    definingStatement: Statement,
    conjunctionDefinition: ConjunctionDefinition)(
    // Looked up from the entries before this one, so in a separate parameter list to keep it out of equality
    val equalityDefinition: Option[StatementDefinition] = None)
  extends ChapterEntry.Standalone with ChapterEntry.HasOptionalExplicitName with ChapterEntry.HasStatementDefinition
{
  override def title: String = s"Definition: ${parentType.name.capitalizeWords} ${name.capitalizeWords}"
  def qualifiedSymbol: String = parentType.symbol + symbol.capitalize

  override def referencedEntries: Set[ChapterEntry] = definingStatement.referencedDefinitions.map(_.associatedChapterEntry) + conjunctionDefinition.referencedEntry + parentType

  override def withSymbol(newSymbol: String): TypeQualifierDefinition = copy(symbol = newSymbol)(equalityDefinition)

  override def generatedInferences: Seq[Inference.FromEntry] = qualifiedTypeDefinition.toSeq.flatMap(d => Seq(d.constructionInference, d.deconstructionInference))

  override def refreshDerivedContext(availableEntries: AvailableEntries): TypeQualifierDefinition = {
    val newEqualityDefinition = availableEntries.equalityDefinitionOption
    if (newEqualityDefinition == equalityDefinition) this else copy()(newEqualityDefinition)
  }
  def withName(newName: Option[String]): TypeQualifierDefinition = copy(explicitName = newName)(equalityDefinition)

  def fullFormat: Format = qualifier.prependFormat(Format.Explicit(s"%1 is", s"${parentType.mainVariableDefinition} is", 2, true, true))
  def allVariableDefinitions: Seq[SimpleVariableDefinition] = parentType.mainVariableDefinition +: qualifier.variableDefinitions
  def allVariableNames: Seq[String] = allVariableDefinitions.map(_.name)
  def allComponents: Seq[TermComponent] = allVariableNames.map(ComponentType.TermComponent(_, Nil))
  val statementDefinition: StatementDefinition = StatementDefinition.Derived(
    qualifiedSymbol,
    allComponents,
    Some(name),
    fullFormat,
    Some(conjunctionDefinition(parentType.statementDefinition(parentType.allVariableNames.indices.map(TermVariable(_, Nil)): _*), definingStatement)),
    this)

  /**
    * The parent type's definition restated in terms of this qualifier's variables, if the qualifier fixes a term it
    * mentions - e.g. "Definition of Function from A → B", which replaces `domain(f)` with `A`.
    */
  @JsonIgnore
  val qualifiedTypeDefinition: Option[QualifiedTypeDefinition] = for {
    equality <- equalityDefinition
    if parentType.defaultQualifier.isEmpty
    qualifiedDefiningStatement <- DeterminingQualifier(this, equality).replaceDeterminedTermsWithVariables(parentType.definingStatement, 1)
  } yield {
    val variableDefinitions = VariableDefinitions.empty.addSimpleTermVariables(allVariableDefinitions)
    // e.g. "f is a function from A → B", i.e. `(f is a function) ∧ (f is from A → B)`
    val typeAndQualifierStatement = conjunctionDefinition(
      parentType.statementDefinition(TermVariable(0, Nil)),
      statementDefinition(allVariableDefinitions.indices.map(TermVariable(_, Nil)): _*))
    def qualifiedInference(premises: Seq[Statement], conclusion: Statement) = {
      Inference.QualifiedStatementDefinition(parentType.name, qualifier.format.originalValue, variableDefinitions, premises, conclusion)
    }
    QualifiedTypeDefinition(
      qualifiedDefiningStatement,
      // The qualifier's own definition is needed to make the qualifier's variables equal to the terms they replace
      qualifiedInference(Seq(qualifiedDefiningStatement, definingStatement), typeAndQualifierStatement),
      qualifiedInference(Seq(typeAndQualifierStatement), qualifiedDefiningStatement))
  }

  override val inferences: Seq[Inference.FromEntry] = statementDefinition.inferences ++
    qualifiedTypeDefinition.toSeq.flatMap(d => Seq(d.constructionInference, d.deconstructionInference))

  /** For the entry page, to show usages of the qualified type definition - e.g. "of Function from A → B" */
  @JsonSerialize
  def qualifiedInferences: Seq[QualifiedInferenceIds] = qualifiedTypeDefinition.toSeq.map { d =>
    QualifiedInferenceIds(s"of ${parentType.name.capitalizeWords} ${qualifier.format.originalValue}", d.constructionInference.id, d.deconstructionInference.id)
  }

  /**
    * The qualifier variables whose values are fixed by the main variable, keyed by their index among the qualifier's
    * own variables. A variable is determined if the definition has a top-level conjunct `X = term` or `term = X`,
    * where `term` only refers to the main variable - e.g. `on A` for a binary operation, defined as `baseSet(∘) = A`,
    * determines A as `baseSet(∘)`.
    */
  def determinedTerms(equalityDefinition: StatementDefinition): Map[Int, Term] = {
    def conjuncts(statement: Statement): Seq[Statement] = conjunctionDefinition.unapply(statement) match {
      case Some((first, second)) => conjuncts(first) ++ conjuncts(second)
      case None => Seq(statement)
    }
    def isTermInMainVariable(term: Term): Boolean = term.usedVariables.statements.isEmpty && term.usedVariables.terms.forall(_.index == 0)
    conjuncts(definingStatement).flatMap {
      case equalityDefinition(TermVariable(index, Nil), term: Term) if index > 0 && isTermInMainVariable(term) => Some((index - 1) -> term)
      case equalityDefinition(term: Term, TermVariable(index, Nil)) if index > 0 && isTermInMainVariable(term) => Some((index - 1) -> term)
      case _ => None
    }.toMapPreservingEarliest
  }

  override def serializedLines: Seq[String] = Seq("qualifier", symbol, "on", parentType.symbol, qualifier.serialized).mkString(" ") +:
    (explicitName.map(n => Seq("name", n.inParens).mkString(" ")).toSeq ++
      Seq(Seq("definition", definingStatement.serialized.inParens).mkString(" "))
    ).indent

  override def replaceDefinitions(
    entryReplacements: Map[ChapterEntry, ChapterEntry],
    expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition],
    entryWithContext: EntryWithContext
  ): TypeQualifierDefinition = {
    TypeQualifierDefinition(
      symbol,
      entryReplacements(parentType).asInstanceOf[TypeDefinition],
      qualifier,
      explicitName,
      definingStatement.replaceDefinitions(expressionDefinitionReplacements),
      entryWithContext.availableEntries.conjunctionDefinitionOption.get)(
      entryWithContext.availableEntries.equalityDefinitionOption)
  }
}

object TypeQualifierDefinition extends ChapterEntryParser {
  override def name: String = "qualifier"
  override def parser(implicit entryParsingContext: EntryParsingContext): Parser[TypeQualifierDefinition] = {
    import entryParsingContext.availableEntries
    for {
      symbol <- Parser.singleWord
      parentType <- Parser.required("on", availableEntries.typeDefinitionParser)
      qualifier <- Qualifier.parser
      expressionParsingContext = ExpressionParsingContext.forTypeDefinition(parentType.mainVariableDefinition +: qualifier.variableDefinitions)
      explicitName <- Parser.optional("name", Parser.allInParens)
      definingStatement <- Parser.required("definition", Statement.parser(expressionParsingContext).inParens)
      conjunctionDefinition = availableEntries.conjunctionDefinitionOption.getOrElse(throw new Exception("Cannot create type qualifier definition without conjunction"))
    } yield TypeQualifierDefinition(symbol, parentType, qualifier, explicitName, definingStatement, conjunctionDefinition)(availableEntries.equalityDefinitionOption)
  }
}

/**
  * A type's definition restated in terms of a qualifier's variables, with its construction
  * (`qualified definition, qualifier definition ⊢ type ∧ qualifier`) and deconstruction
  * (`type ∧ qualifier ⊢ qualified definition`).
  */
case class QualifiedTypeDefinition(
  definingStatement: Statement,
  constructionInference: Inference.QualifiedStatementDefinition,
  deconstructionInference: Inference.QualifiedStatementDefinition)
