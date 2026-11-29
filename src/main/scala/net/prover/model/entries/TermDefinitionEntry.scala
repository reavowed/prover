package net.prover.model.entries

import com.fasterxml.jackson.annotation.{JsonIgnore, JsonIgnoreProperties}
import com.fasterxml.jackson.databind.annotation.JsonSerialize
import net.prover.entries.{EntryParsingContext, EntryWithContext}
import net.prover.model._
import net.prover.model.definitions.ExpressionDefinition.ComponentType
import net.prover.model.definitions.{ExpressionDefinition, StatementDefinition, TermDefinition}
import net.prover.model.expressions._
import net.prover.parsing.Parser

import scala.util.{Failure, Success, Try}

@JsonIgnoreProperties(Array("determiningQualifiers", "definition", "equalityDefinition"))
case class TermDefinitionEntry(
    baseSymbol: String,
    boundVariableNames: Seq[String],
    componentTypes: Seq[ComponentType],
    disambiguator: Option[String],
    explicitName: Option[String],
    format: Format.Basic,
    premises: Seq[Statement],
    definition: TermDefinitionEntry.Definition,
    shorthand: Option[String],
    attributes: Seq[String],
    disambiguatorAdders: Seq[DisambiguatorAdder],
    determiningQualifiers: Seq[DeterminingQualifier] = Nil,
    equalityDefinition: Option[StatementDefinition] = None)
  extends ExpressionDefinitionEntry
    with TypedExpressionDefinitionEntry[TermDefinitionEntry]
    with TermDefinition
{
  /** The property that defines this term, where `$0` is the term itself. */
  @JsonSerialize
  override def definitionPredicate: Statement = definition.predicate
  /** For the entry page: what this term is defined to be equal to, if it's defined by equality. */
  @JsonSerialize
  def value: Option[Term] = definition.asOptionalInstanceOf[TermDefinitionEntry.Equality].map(_.value)
  @JsonIgnore
  def justification: Option[TermJustification] = definition.asOptionalInstanceOf[TermDefinitionEntry.Property].flatMap(_.justification)
  /** For the entry page: the inference that justifies this term's definition, if it's defined by a property. */
  @JsonSerialize
  def justificationInferenceId: Option[String] = justification.map(_.inference.id)

  /** Whether this term's justification proves that it's the only one with the property that defines it. */
  @JsonIgnore
  def isUnique: Boolean = justification.exists(_.provesUniqueness)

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
    restateForDeterminingQualifiers(definitionInference).map { restatement =>
      restatement.qualifier -> Inference.QualifiedStatementDefinition(
        name,
        restatement.qualifierText,
        restatement.variableDefinitions,
        restatement.premises,
        restatement.conclusion)
    }
  }

  /**
    * Restates an inference about this term, whose first premises must be this term's own, for each qualifier as described
    * for [[qualifiedDefinitionInferences]]. The qualifier's variables come after the inference's.
    */
  private def restateForDeterminingQualifiers(inference: Inference): Seq[TermDefinitionEntry.QualifiedRestatement] = {
    for {
      (typeStatement, premiseIndex, mainIndex) <- TermDefinitionEntry.getTypeStatementPremises(premises)
      if variableDefinitions.statements.isEmpty
      determiningQualifier <- determiningQualifiers
      qualifier = determiningQualifier.qualifier
      if qualifier.parentType.statementDefinition == typeStatement.definition
      offset = inference.variableDefinitions.terms.length
      otherPremises = inference.premises.patch(premiseIndex, Nil, 1)
      case (replacedPremises :+ replacedConclusion) <- determiningQualifier.replaceDeterminedTermsWithVariables(otherPremises :+ inference.conclusion, offset, mainIndex)
    } yield {
      // e.g. "f is a function from A → B", i.e. `(f is a function) ∧ (f is from A → B)`
      val typeAndQualifierStatement = qualifier.conjunctionDefinition(
        typeStatement,
        qualifier.statementDefinition((TermVariable(mainIndex, Nil) +: determiningQualifier.variableDefinitions.indices.map(i => TermVariable(offset + i, Nil))): _*))
      TermDefinitionEntry.QualifiedRestatement(
        qualifier,
        inference.variableDefinitions.addSimpleTermVariables(determiningQualifier.variableDefinitions),
        replacedPremises.patch(premiseIndex, Seq(typeAndQualifierStatement), 0),
        replacedConclusion)
    }
  }

  /** The variables to state this term's uniqueness with - its own, followed by one for something with its property. */
  private lazy val uniquenessVariableDefinitions: VariableDefinitions = {
    val usedNames = (variableDefinitions.statements ++ variableDefinitions.terms).map(_.name) ++
      determiningQualifiers.flatMap(_.variableDefinitions).map(_.name)
    val preferredNames = justification.toSeq.flatMap(_.result.conclusion.asOptionalInstanceOf[DefinedStatement]).flatMap(_.boundVariableNames)
    val possibleNames = preferredNames.iterator ++ ('a' to 'z').iterator.map(_.toString) ++ Iterator.from(1).map(i => s"x_$i")
    variableDefinitions.addSimpleTermVariableNames(Seq(possibleNames.find(!usedNames.contains(_)).get))
  }

  /** States that anything with the property that defines this term is equal to it. */
  @JsonIgnore
  lazy val uniquenessInference: Option[Inference.TermUniqueness] = {
    for {
      equality <- equalityDefinition
      if isUnique
    } yield {
      val variable = TermVariable(variableDefinitions.terms.length, Nil)
      Inference.TermUniqueness(
        name,
        None,
        uniquenessVariableDefinitions,
        premises :+ definitionPredicate.specify(Seq(variable), 0, 0).get,
        equality(variable, defaultValue))
    }
  }

  /** The uniqueness of this term restated for each qualifier, in the same way as [[qualifiedDefinitionInferences]]. */
  @JsonIgnore
  lazy val qualifiedUniquenessInferences: Seq[(TypeQualifierDefinition, Inference.TermUniqueness)] = {
    uniquenessInference.toSeq.flatMap(restateForDeterminingQualifiers).map { restatement =>
      restatement.qualifier -> Inference.TermUniqueness(
        name,
        Some(restatement.qualifierText),
        restatement.variableDefinitions,
        restatement.premises,
        restatement.conclusion)
    }
  }

  @JsonIgnore
  def allUniquenessInferences: Seq[Inference.TermUniqueness] = uniquenessInference.toSeq ++ qualifiedUniquenessInferences.map(_._2)

  override def inferences: Seq[Inference.FromEntry] = super[TermDefinition].inferences ++ generatedInferences

  /** For the entry page, to show usages of each qualified definition - e.g. "from A → B" */
  @JsonSerialize
  def qualifiedInferences: Seq[QualifiedTermInferenceId] = qualifiedDefinitionInferences.map { case (qualifier, inference) =>
    QualifiedTermInferenceId(qualifier.qualifier.format.originalValue, inference.id)
  }
  /** For the entry page, to show usages of this term's uniqueness */
  @JsonSerialize
  def uniquenessInferenceId: Option[String] = uniquenessInference.map(_.id)
  @JsonSerialize
  def qualifiedUniquenessInferenceIds: Seq[QualifiedTermInferenceId] = qualifiedUniquenessInferences.map { case (qualifier, inference) =>
    QualifiedTermInferenceId(qualifier.qualifier.format.originalValue, inference.id)
  }

  override def withSymbol(newSymbol: String): TermDefinitionEntry = copy(baseSymbol = newSymbol)

  override def generatedInferences: Seq[Inference.FromEntry] = qualifiedDefinitionInferences.map(_._2) ++ allUniquenessInferences

  // Equality is already by symbol only (from TermDefinition), so this context isn't part of it
  override def refreshDerivedContext(availableEntries: AvailableEntries): TermDefinitionEntry = {
    val newDeterminingQualifiers = TermDefinitionEntry.getDeterminingQualifiers(premises)(availableEntries)
    val newDefinition = definition.updateJustificationInferenceSummaries(availableEntries)
    val newEqualityDefinition = availableEntries.equalityDefinitionOption
    if (newDeterminingQualifiers == determiningQualifiers && (newDefinition eq definition) && newEqualityDefinition == equalityDefinition)
      this
    else
      copy(definition = newDefinition, determiningQualifiers = newDeterminingQualifiers, equalityDefinition = newEqualityDefinition)
  }
  def withDisambiguator(newDisambiguator: Option[String]): TermDefinitionEntry = copy(disambiguator = newDisambiguator)
  override def withName(newName: Option[String]): TermDefinitionEntry = copy(explicitName = newName)
  override def withShorthand(newShorthand: Option[String]): TermDefinitionEntry = copy(shorthand = newShorthand)
  override def withAttributes(newAttributes: Seq[String]): TermDefinitionEntry = copy(attributes = newAttributes)
  override def withFormat(newFormat: Format.Basic): TermDefinitionEntry = copy(format = newFormat)
  def withDisambiguatorAdders(newDisambiguatorAdders: Seq[DisambiguatorAdder]): TermDefinitionEntry = copy(disambiguatorAdders = newDisambiguatorAdders)
  def withDefinition(newDefinition: TermDefinitionEntry.Definition): TermDefinitionEntry = copy(definition = newDefinition)

  override def serializedLines: Seq[String] = Seq(s"term $baseSymbol $serializedComponents") ++
    (disambiguator.map(d => s"disambiguator $d").toSeq ++
      explicitName.map(n => s"name ($n)").toSeq ++
      format.serialized.toSeq ++
      (if (premises.nonEmpty) Seq(s"premises (${premises.map(_.serialized).mkString(", ")})") else Nil) ++
      Seq("(" + definitionPredicate.serialized + ")") ++
      justification.map(j => s"justification ${j.serialized}").toSeq ++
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
      definition.replaceDefinitions(expressionDefinitionReplacements, entryWithContext.availableEntries),
      shorthand,
      attributes,
      disambiguatorAdders.map(_.replaceDefinitions(expressionDefinitionReplacements)),
      TermDefinitionEntry.getDeterminingQualifiers(newPremises)(entryWithContext.availableEntries),
      entryWithContext.availableEntries.equalityDefinitionOption)
  }
}

object TermDefinitionEntry extends ChapterEntryParser {
  override val name: String = "term"

  /** An inference about a term, restated for a qualifier on the type of one of its components. */
  private case class QualifiedRestatement(
    qualifier: TypeQualifierDefinition,
    variableDefinitions: VariableDefinitions,
    premises: Seq[Statement],
    conclusion: Statement)
  {
    def qualifierText: String = qualifier.qualifier.format.originalValue
  }

  sealed trait Definition {
    def predicate: Statement
    def updateJustificationInferenceSummaries(availableEntries: AvailableEntries): Definition
    def replaceDefinitions(expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition], availableEntries: AvailableEntries): Definition
    /** Checks that this is a valid definition given the entries before the term, for a term with the given premises. */
    def validate(premises: Seq[Statement])(implicit availableEntries: AvailableEntries): Try[Unit]
  }

  /** Defines a term to be equal to some other term, so that it doesn't need a justification. */
  case class Equality(value: Term, equalityDefinition: StatementDefinition) extends Definition {
    override val predicate: Statement = equalityDefinition(FunctionParameter(0, 0), value.insertExternalParameters(1))
    override def updateJustificationInferenceSummaries(availableEntries: AvailableEntries): Definition = this
    override def replaceDefinitions(expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition], availableEntries: AvailableEntries): Definition = {
      Equality(
        value.replaceDefinitions(expressionDefinitionReplacements),
        expressionDefinitionReplacements.get(equalityDefinition).flatMap(_.asOptionalInstanceOf[StatementDefinition]).getOrElse(equalityDefinition))
    }
    override def validate(premises: Seq[Statement])(implicit availableEntries: AvailableEntries): Try[Unit] = {
      if (availableEntries.equalityDefinitionOption.contains(equalityDefinition))
        Success(())
      else
        Failure(new Exception("Definition by equality is not possible without equality"))
    }
  }
  object Equality {
    /** Recognises a predicate of the form `$ = A`, where A doesn't mention `$`. */
    def fromPredicate(predicate: Statement)(implicit availableEntries: AvailableEntries): Option[Equality] = {
      availableEntries.equalityDefinitionOption.flatMap { equalityDefinition =>
        predicate match {
          case DefinedStatement(Seq(FunctionParameter(0, 0), term: Term), `equalityDefinition`) =>
            term.removeExternalParameters(1).map(Equality(_, equalityDefinition))
          case _ =>
            None
        }
      }
    }
  }

  /**
    * Defines a term to be something with a given property. The justification is that such a thing exists. This is always
    * given when parsing or editing - it's only optional so that definitions can be constructed without one in tests.
    */
  case class Property(predicate: Statement, justification: Option[TermJustification] = None) extends Definition {
    override def updateJustificationInferenceSummaries(availableEntries: AvailableEntries): Definition = {
      val newJustification = justification.map(_.updateInferenceSummaries(availableEntries))
      if (newJustification.zip(justification).forall(_ eq _)) this else copy(justification = newJustification)
    }
    override def replaceDefinitions(expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition], availableEntries: AvailableEntries): Definition = {
      Property(
        predicate.replaceDefinitions(expressionDefinitionReplacements),
        justification.map(_.replaceDefinitions(expressionDefinitionReplacements, availableEntries)))
    }
    override def validate(premises: Seq[Statement])(implicit availableEntries: AvailableEntries): Try[Unit] = {
      justification match {
        case Some(justification) => justification.validate(premises, predicate)
        case None => Success(())
      }
    }
  }

  object WithDefinition {
    def unapply(term: TermDefinitionEntry): Some[Definition] = Some(term.definition)
  }

  private def definitionParser(symbol: String, premises: Seq[Statement], expressionParsingContext: ExpressionParsingContext): Parser[Definition] = {
    given availableEntries: AvailableEntries = expressionParsingContext.availableEntries
    for {
      predicate <- Statement.parser(expressionParsingContext.addInitialParameter("_")).inParens
      justificationIds <- Parser.optional("justification", Parser.wordsInParens)
    } yield {
      def fail(message: String) = throw new Exception(s"Invalid definition of term '$symbol': $message")
      (Equality.fromPredicate(predicate), justificationIds) match {
        case (Some(equality), None) =>
          equality
        case (Some(_), Some(_)) =>
          fail("a definition by equality does not need a justification")
        case (None, None) =>
          fail("no justification given")
        case (None, Some(inferenceId +: extractionIds)) if extractionIds.length <= 1 =>
          Property(predicate, Some(TermJustification.fromIds(inferenceId, extractionIds.headOption, premises, predicate).recover(e => fail(e.getMessage)).get))
        case (None, Some(_)) =>
          fail("a justification must be an inference id and optionally an extraction id")
      }
    }
  }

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
      definition <- definitionParser(baseSymbol, premises, expressionParsingContext)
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
        definition,
        shorthand,
        attributes,
        disambiguatorAdders,
        getDeterminingQualifiers(premises)(entryParsingContext.availableEntries),
        entryParsingContext.availableEntries.equalityDefinitionOption)
    }
  }
}


/** A qualified definition or uniqueness inference of a term, as sent to the entry page. `description` is e.g. "from A → B". */
case class QualifiedTermInferenceId(description: String, inferenceId: String)
