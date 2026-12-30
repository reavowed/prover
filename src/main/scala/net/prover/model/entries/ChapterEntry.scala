package net.prover.model.entries

import com.fasterxml.jackson.databind.annotation.JsonSerialize
import net.prover.books.keys.WithKeyProperty
import net.prover.entries.{EntryParsingContext, EntryWithContext}
import net.prover.model.definitions.{ExpressionDefinition, StatementDefinition}
import net.prover.model.expressions.Statement
import net.prover.model.{AvailableEntries, ExpressionParsingContext, Inference, SimpleVariableDefinition}
import net.prover.parsing.{KnownWordParser, Parser}
import net.prover.util.IndefiniteArticle

import scala.util.Try

trait ChapterEntry {
  @JsonSerialize
  def name: String
  def inferences: Seq[Inference.FromEntry]
  def serializedLines: Seq[String]
  def referencedEntries: Set[ChapterEntry]

  def replaceDefinitions(
    entryReplacements: Map[ChapterEntry, ChapterEntry],
    expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition],
    entryWithContext: EntryWithContext
  ): ChapterEntry

  /**
    * Inferences that are generated from this entry in combination with other entries (e.g. the qualified versions of a
    * property's definition, which also depend on the qualifiers available on its type), rather than from this entry
    * alone. Changes to the other entries can remove or change these, so changes to the books check they're not cited.
    */
  def generatedInferences: Seq[Inference.FromEntry] = Nil

  /**
    * Recalculates anything this entry stores about the entries before it (given as `availableEntries`), such as the
    * qualifiers it generates qualified inferences from. Returns this same object if nothing has changed. This context
    * isn't part of the entry's equality, so a refreshed entry is still equal to the original.
    */
  def refreshDerivedContext(availableEntries: AvailableEntries): ChapterEntry = this

  def validate(): Unit = {}
}

object ChapterEntry {
  implicit val keyProperty: WithKeyProperty[ChapterEntry] = _.name

  trait Standalone extends ChapterEntry {
    @JsonSerialize
    def title: String
  }

  trait HasSymbol extends ChapterEntry {
    def symbol: String
    def withSymbol(newSymbol: String): ChapterEntry
  }
  trait HasParentType extends ChapterEntry {
    def parentType: TypeDefinition
  }
  trait HasChangeableName extends ChapterEntry {
    def withName(newName: String): ChapterEntry
  }
  trait HasMainVariable extends ChapterEntry {
    def mainVariableDefinition: SimpleVariableDefinition
    def withMainVariableDefinition(newMainVariableDefinition: SimpleVariableDefinition): ChapterEntry
  }
  trait HasDefiningStatement extends ChapterEntry {
    def definingStatement: Statement
    def withDefiningStatement(newDefiningStatement: Statement): ChapterEntry
    def definingStatementParsingContext(implicit availableEntries: AvailableEntries): ExpressionParsingContext
  }
  trait HasOptionalExplicitName extends ChapterEntry with HasSymbol {
    def explicitName: Option[String]
    override def name: String = explicitName.getOrElse(symbol)
    def withName(newName: Option[String]): ChapterEntry
  }
  trait HasStatementDefinition extends ChapterEntry {
    def statementDefinition: StatementDefinition
  }
  /** An entry whose definition is only valid because of what other inferences prove. */
  trait HasJustifications extends ChapterEntry {
    def justifications: Seq[Justification]
    /** Checks that this is a valid definition given the entries before it. */
    def validateDefinition(implicit availableEntries: AvailableEntries): Try[Unit]
  }
  trait HasArticle extends ChapterEntry {
    @JsonSerialize
    val article: String = IndefiniteArticle.forPhrase(name)
  }

  val parsers: Seq[ChapterEntryParser] = Seq(
    Comment,
    StatementDefinitionEntry,
    TermDefinitionEntry,
    TypeDefinition,
    TypeQualifierDefinition,
    PropertyDefinitionOnType,
    RelatedObjectDefinition,
    TypeRelationDefinition,
    StandalonePropertyDefinition,
    Axiom,
    Theorem,
    DisplayShorthand,
    WritingShorthand)

  def parser(implicit entryParsingContext: EntryParsingContext): KnownWordParser[ChapterEntry] = {
    KnownWordParser.select(parsers.map(_.knownWordParser(entryParsingContext)))
  }
}
