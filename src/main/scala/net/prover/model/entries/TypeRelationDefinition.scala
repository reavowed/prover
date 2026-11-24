package net.prover.model.entries

import com.fasterxml.jackson.annotation.{JsonIgnore, JsonIgnoreProperties}
import com.fasterxml.jackson.databind.annotation.JsonSerialize
import net.prover.entries.{EntryParsingContext, EntryWithContext}
import net.prover.model._
import net.prover.model.definitions.ExpressionDefinition.ComponentType
import net.prover.model.definitions.ExpressionDefinition.ComponentType.TermComponent
import net.prover.model.definitions.{ExpressionDefinition, StatementDefinition}
import net.prover.model.expressions.{Statement, Term, TermVariable}
import net.prover.model.proof.SubstitutionContext
import net.prover.parsing.Parser
import net.prover.proving.structure.definitions.ConjunctionDefinition

@JsonIgnoreProperties(Array("firstDeterminingQualifiers", "secondDeterminingQualifiers"))
case class TypeRelationDefinition(
    symbol: String,
    firstType: TypeDefinition,
    secondType: TypeDefinition,
    firstVariable: SimpleVariableDefinition,
    secondVariable: SimpleVariableDefinition,
    linkingPhrase: String,
    explicitName: Option[String],
    definingStatement: Statement,
    conjunctionDefinition: ConjunctionDefinition)(
    // Worked out from the entries before this one, so in a separate parameter list to keep it out of equality
    val firstDeterminingQualifiers: Seq[DeterminingQualifier] = Nil,
    val secondDeterminingQualifiers: Seq[DeterminingQualifier] = Nil)
  extends ChapterEntry.Standalone with ChapterEntry.HasOptionalExplicitName with ChapterEntry.HasStatementDefinition
{
  override val title: String = s"Definition: ${name.capitalizeWords}"

  override def referencedEntries: Set[ChapterEntry] = definingStatement.referencedDefinitions.map(_.associatedChapterEntry) + conjunctionDefinition.referencedEntry + firstType + secondType

  override def withSymbol(newSymbol: String): ChapterEntry = copy(symbol = newSymbol)(firstDeterminingQualifiers, secondDeterminingQualifiers)
  override def withName(newName: Option[String]): ChapterEntry = copy(explicitName = newName)(firstDeterminingQualifiers, secondDeterminingQualifiers)

  override def generatedInferences: Seq[Inference.FromEntry] = qualifiedVersions.flatMap(v => Seq(v.constructionInference, v.deconstructionInference))

  override def refreshDerivedContext(availableEntries: AvailableEntries): TypeRelationDefinition = {
    val newFirstDeterminingQualifiers = DeterminingQualifier.forType(firstType)(availableEntries)
    val newSecondDeterminingQualifiers = DeterminingQualifier.forType(secondType)(availableEntries)
    if (newFirstDeterminingQualifiers == firstDeterminingQualifiers && newSecondDeterminingQualifiers == secondDeterminingQualifiers) this
    else copy()(newFirstDeterminingQualifiers, newSecondDeterminingQualifiers)
  }

  def allVariableDefinitions: Seq[SimpleVariableDefinition] = Seq(firstVariable, secondVariable)
  def allVariableNames: Seq[String] = allVariableDefinitions.map(_.name)
  def allComponents: Seq[TermComponent] = allVariableNames.map(ComponentType.TermComponent(_, Nil))

  def format = Format.Explicit(s"%1 $linkingPhrase %2", s"${firstVariable.name} $linkingPhrase ${secondVariable.name}", 3, true, true)

  override def validate(): Unit = {
    if (firstType.defaultQualifier.isDefined) throw new Exception("Cannot relate a type with a default qualifier")
    if (secondType.defaultQualifier.isDefined) throw new Exception("Cannot relate a type with a default qualifier")
  }

  override val statementDefinition: StatementDefinition = StatementDefinition.Derived(
    symbol,
    allComponents,
    Some(name),
    format,
    Some(conjunctionDefinition(firstType.statementDefinition(TermVariable(0, Nil)), conjunctionDefinition(secondType.statementDefinition(TermVariable(1, Nil)), definingStatement))),
    this)

  /**
    * The definition restated in terms of a qualifier on each type that fixes terms it mentions, for qualifiers whose
    * variables can be shared - e.g. "Definition of Left Distributivity on A", for ∘ and ∗ both binary operations on A.
    *
    * The definition must equate each term fixed by the second qualifier with one fixed by the first, in a top-level
    * conjunct - e.g. `baseSet(∘) = baseSet(∗)`. Those conjuncts are dropped, as they follow from the qualifiers, and the
    * terms on both sides are replaced by the first qualifier's variables. Qualifiers whose variables can't all be
    * shared in this way aren't yet supported.
    */
  @JsonIgnore
  val qualifiedVersions: Seq[QualifiedDefinitionVersion] = for {
    firstQualifier <- firstDeterminingQualifiers
    secondQualifier <- secondDeterminingQualifiers
    version <- qualifiedVersion(firstQualifier, secondQualifier)
  } yield version

  private def qualifiedVersion(firstQualifier: DeterminingQualifier, secondQualifier: DeterminingQualifier): Option[QualifiedDefinitionVersion] = {
    val offset = allVariableDefinitions.length
    val firstVariableCount = firstQualifier.variableDefinitions.length
    val firstTerms = firstQualifier.determinedTermsFor(0)
    val secondTerms = secondQualifier.determinedTermsFor(1)
    def indexOf(terms: Seq[(Int, Term)], term: Term): Option[Int] = terms.find(_._2 == term).map(_._1)
    // The qualifier variables equated by a statement, as (second qualifier's index, first qualifier's index)
    def equatedVariables(statement: Statement): Option[(Int, Int)] = statement match {
      case firstQualifier.equalityDefinition(left: Term, right: Term) =>
        (indexOf(secondTerms, right) zip indexOf(firstTerms, left)) orElse (indexOf(secondTerms, left) zip indexOf(firstTerms, right))
      case _ =>
        None
    }
    // Removes the top-level conjuncts that equate qualifier variables, keeping the structure of the rest
    def removeEquations(statement: Statement): (Option[Statement], Map[Int, Int]) = {
      equatedVariables(statement) match {
        case Some(equated) =>
          (None, Map(equated))
        case None =>
          conjunctionDefinition.unapply(statement) match {
            case Some((first, second)) =>
              val (newFirst, firstEquations) = removeEquations(first)
              val (newSecond, secondEquations) = removeEquations(second)
              val newStatement = (newFirst, newSecond) match {
                case (Some(f), Some(s)) => Some(conjunctionDefinition(f, s))
                case (f, s) => f orElse s
              }
              (newStatement, firstEquations ++ secondEquations)
            case None =>
              (Some(statement), Map.empty)
          }
      }
    }
    val (remainingStatementOption, sharedVariables) = removeEquations(definingStatement)
    for {
      remainingStatement <- remainingStatementOption
      if secondQualifier.variableDefinitions.indices.forall(sharedVariables.contains)
      // The second qualifier's terms are first replaced by variables of their own, after the first qualifier's, which
      // are then identified with the first qualifier's variables they're equated with
      Seq(withSecondVariables) <- secondQualifier.replaceAnyDeterminedTermsWithVariables(Seq(remainingStatement), offset + firstVariableCount, 1)
      Seq(withBothVariables) <- firstQualifier.replaceAnyDeterminedTermsWithVariables(Seq(withSecondVariables), offset, 0)
      sharedVariableTerms = secondQualifier.variableDefinitions.indices.map(i => TermVariable(offset + sharedVariables(i), Nil))
      qualifiedDefiningStatement <- withBothVariables.applySubstitutions(Substitutions(Nil, (0 until offset + firstVariableCount).map(TermVariable(_, Nil)) ++ sharedVariableTerms))(SubstitutionContext.outsideProof)
    } yield {
      // The usual forms of the qualifiers in proofs, e.g. "∘ is a binary operation on A" and "∗ is a binary operation on A"
      val firstTypeAndQualifierStatement = conjunctionDefinition(
        firstType.statementDefinition(TermVariable(0, Nil)),
        firstQualifier.qualifier.statementDefinition(TermVariable(0, Nil) +: firstQualifier.variableDefinitions.indices.map(i => TermVariable(offset + i, Nil)): _*))
      val secondTypeAndQualifierStatement = conjunctionDefinition(
        secondType.statementDefinition(TermVariable(1, Nil)),
        secondQualifier.qualifier.statementDefinition(TermVariable(1, Nil) +: sharedVariableTerms: _*))
      val relationStatement = statementDefinition(TermVariable(0, Nil), TermVariable(1, Nil))
      def qualifiedInference(premises: Seq[Statement], conclusion: Statement): Inference.QualifiedStatementDefinition = {
        val variableDefinitions = VariableDefinitions.empty.addSimpleTermVariables(allVariableDefinitions ++ firstQualifier.variableDefinitions)
        // e.g. "Definition of Left Distributivity on A"
        Inference.QualifiedStatementDefinition(name, firstQualifier.qualifier.qualifier.format.originalValue, variableDefinitions, premises, conclusion)
      }
      QualifiedDefinitionVersion(
        firstQualifier.qualifier,
        qualifiedDefiningStatement,
        // `∘ is a binary operation on A, ∗ is a binary operation on A, ∀ a, b, c ∈ A ... ⊢ ∘ left-distributes over ∗`
        qualifiedInference(Seq(firstTypeAndQualifierStatement, secondTypeAndQualifierStatement, qualifiedDefiningStatement), relationStatement),
        // `∘ left-distributes over ∗, ∘ is a binary operation on A, ∗ is a binary operation on A ⊢ ∀ a, b, c ∈ A ...`,
        // with the relation first, as the premise that the deconstruction is applied to
        qualifiedInference(Seq(relationStatement, firstTypeAndQualifierStatement, secondTypeAndQualifierStatement), qualifiedDefiningStatement))
    }
  }

  override val inferences: Seq[Inference.FromEntry] = statementDefinition.inferences ++
    qualifiedVersions.flatMap(v => Seq(v.constructionInference, v.deconstructionInference))

  /** For the entry page, to show usages of each qualified version - e.g. "on A" */
  @JsonSerialize
  def qualifiedInferences: Seq[QualifiedInferenceIds] = qualifiedVersions.map { v =>
    QualifiedInferenceIds(v.qualifier.qualifier.format.originalValue, v.constructionInference.id, v.deconstructionInference.id)
  }

  override def serializedLines: Seq[String] = Seq("typeRelation", symbol, linkingPhrase.inParens, firstType.symbol, firstVariable.serialized, secondType.symbol, secondVariable.serialized).mkString(" ") +:
    ( explicitName.map(n => Seq("name", n.inParens).mkString(" ")).toSeq :+
      Seq("definition", definingStatement.serialized.inParens).mkString(" ")).indent

  override def replaceDefinitions(
    entryReplacements: Map[ChapterEntry, ChapterEntry],
    expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition],
    entryWithContext: EntryWithContext
  ): ChapterEntry = {
    TypeRelationDefinition(
      symbol,
      entryReplacements(firstType).asInstanceOf[TypeDefinition],
      entryReplacements(secondType).asInstanceOf[TypeDefinition],
      firstVariable,
      secondVariable,
      linkingPhrase,
      explicitName,
      definingStatement.replaceDefinitions(expressionDefinitionReplacements),
      entryWithContext.availableEntries.conjunctionDefinitionOption.get)(
      DeterminingQualifier.forType(entryReplacements(firstType).asInstanceOf[TypeDefinition])(entryWithContext.availableEntries),
      DeterminingQualifier.forType(entryReplacements(secondType).asInstanceOf[TypeDefinition])(entryWithContext.availableEntries))
  }
}


object TypeRelationDefinition extends ChapterEntryParser {
  override def name: String = "typeRelation"
  override def parser(implicit entryParsingContext: EntryParsingContext): Parser[TypeRelationDefinition] = {
    import entryParsingContext.availableEntries
    for {
      symbol <- Parser.singleWord
      linkingPhrase <- Parser.allInParens
      firstType <- availableEntries.typeDefinitionParser
      firstVariableDefinition <- SimpleVariableDefinition.parser
      secondType <- availableEntries.typeDefinitionParser
      secondVariableDefinition <- SimpleVariableDefinition.parser
      explicitName <- Parser.optional("name", Parser.allInParens)
      expressionParsingContext = ExpressionParsingContext.forTypeDefinition(Seq(firstVariableDefinition, secondVariableDefinition))
      definingStatement <- Parser.required("definition", Statement.parser(expressionParsingContext).inParens)
      conjunctionDefinition = availableEntries.conjunctionDefinitionOption.getOrElse(throw new Exception("Cannot create type qualifier definition without conjunction"))
    } yield TypeRelationDefinition(symbol, firstType, secondType, firstVariableDefinition, secondVariableDefinition, linkingPhrase, explicitName, definingStatement, conjunctionDefinition)(
      DeterminingQualifier.forType(firstType),
      DeterminingQualifier.forType(secondType))
  }
}
