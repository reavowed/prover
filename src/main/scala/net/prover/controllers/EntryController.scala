package net.prover.controllers

import net.prover.books.keys.ListWithKeys
import net.prover.books.model.Book
import net.prover.controllers.models.LinkSummary
import net.prover.entries.{EntryWithContext, GlobalContext}
import net.prover.exceptions.{BadRequestException, MissingAttributeException}
import net.prover.model._
import net.prover.model.definitions.ExpressionDefinition
import net.prover.model.entries._
import net.prover.model.expressions.Statement
import net.prover.theorems.GetReferencedInferences
import net.prover.util.FunctorTypes._
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.http.ResponseEntity
import org.springframework.web.bind.annotation._

import scala.util.{Failure, Success, Try}

@RestController
@RequestMapping(Array("/books/{bookKey}/{chapterKey}/{entryKey}"))
class EntryController @Autowired() (val bookService: BookService) extends UsageFinder with ParameterValidation with ReactViews {
  @GetMapping(value = Array(""), produces = Array("text/html;charset=UTF-8"))
  def getEntry(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String
  ): ResponseEntity[_] = {
    (for {
      entryWithContext <- bookService.findEntry[ChapterEntry](bookKey, chapterKey, entryKey)
      (viewName, baseProps) <- entryWithContext.entry match {
        case axiom: Axiom =>
          Success(("AxiomPage", Map("axiom" -> axiom)))
        case theorem: Theorem =>
          Success(("TheoremPage", Map("theorem" -> theorem, "inferences" -> BookService.getInferenceLinks(GetReferencedInferences(entryWithContext), entryWithContext.globalContext))))
        case statementDefinition: StatementDefinitionEntry =>
          Success(("StatementDefinition", Map("definition" -> statementDefinition)))
        case termDefinition: TermDefinitionEntry =>
          Success(("TermDefinition", Map("definition" -> termDefinition, "justifications" -> getJustificationLinks(termDefinition, entryWithContext))))
        case typeDefinition: TypeDefinition =>
          Success(("TypeDefinition", Map("definition" -> typeDefinition)))
        case typeQualifierDefinition: TypeQualifierDefinition =>
          Success(("TypeQualifierDefinition", Map("definition" -> typeQualifierDefinition)))
        case typeRelationDefinition: TypeRelationDefinition =>
          Success(("TypeRelationDefinition", Map("definition" -> typeRelationDefinition)))
        case propertyDefinitionOnType: PropertyDefinitionOnType =>
          Success(("PropertyDefinitionOnType", Map("definition" -> propertyDefinitionOnType, "justifications" -> getJustificationLinks(propertyDefinitionOnType, entryWithContext))))
        case relatedObjectDefinition: RelatedObjectDefinition =>
          Success(("RelatedObjectDefinition", Map("definition" -> relatedObjectDefinition, "justifications" -> getJustificationLinks(relatedObjectDefinition, entryWithContext))))
        case standalonePropertyDefinition: StandalonePropertyDefinition =>
          Success(("StandalonePropertyDefinition", Map("definition" -> standalonePropertyDefinition)))
        case _ =>
          Failure(BadRequestException(s"Cannot view ${entryWithContext.entry.getClass.getSimpleName}"))
      }
    } yield {
      import entryWithContext._
      import entryWithContext.given
      val index = chapterWithContext.entriesWithContexts.findIndexWhere(_.entry == entry).getOrElse(throw new Exception("Entry somehow didn't exist"))
      val previous = chapterWithContext.entriesWithContexts.lift(index - 1).map(LinkSummary(_))
      val next = chapterWithContext.entriesWithContexts.lift(index + 1).map(LinkSummary(_))
      createReactView(viewName, entry.name, baseProps ++ Map(
        "url" -> BookService.getEntryUrl(entryWithContext),
        "bookLink" -> LinkSummary(chapterWithContext.bookWithContext),
        "chapterLink" -> LinkSummary(chapterWithContext),
        "previous" -> previous,
        "next" -> next,
        "usages" -> getInferenceUsages(entry),
        "binaryRelations" -> getBinaryRelations(provingContext)) ++
        getGeneralDisplayProps(availableEntries.addEntry(entryWithContext)))
    }).toResponseEntity
  }

  case class BinaryStatementSummary(symbol: String, template: Statement, attributes: Seq[String], isTransitive: Boolean)
  private def getBinaryRelations(provingContext: ProvingContext): Seq[BinaryStatementSummary] = {
    provingContext.definedBinaryJoiners.map { relation =>
      BinaryStatementSummary(relation.symbol, relation.template, relation.attributes, provingContext.transitivities.exists(_.isTransitivityForJoiner(relation)))
    }
  }

  @PutMapping(value = Array("/name"), produces = Array("application/json;charset=UTF-8"))
  def editName(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) newName: String
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (entry: ChapterEntry.HasChangeableName, _) =>
        getMandatoryString(newName, "name").map(entry.withName)
      case (entry: ChapterEntry.HasOptionalExplicitName, _) =>
        Success(entry.withName(getOptionalString(newName)))
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot set name of ${entry.getClass.getName}"))
    }
  }

  @PutMapping(value = Array("/symbol"), produces = Array("application/json;charset=UTF-8"))
  def editSymbol(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) newSymbol: String
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (entry: ChapterEntry.HasSymbol, _) =>
        Success(entry.withSymbol(newSymbol))
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot edit symbol of ${entry.getClass.getName}"))
    }
  }

  @PutMapping(value = Array("/disambiguator"), produces = Array("application/json;charset=UTF-8"))
  def editDisambiguator(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) newDisambiguator: String
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (definition: TermDefinitionEntry, _) =>
        for {
          disambiguator <- getOptionalSingleWord(newDisambiguator, "Disambiguator")
        } yield definition.withDisambiguator(disambiguator)
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot edit symbol of ${entry.getClass.getName}"))
    }
  }

  @PutMapping(value = Array("/disambiguatorAdders"), produces = Array("application/json;charset=UTF-8"))
  def editDisambiguatorAdders(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) serializedNewDisambiguatorAdders: Seq[String]
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (definition: TermDefinitionEntry, availableEntries) =>
        for {
          newDisambiguatorAdders <- serializedNewDisambiguatorAdders.mapWithIndex((s, i) => DisambiguatorAdder.parser(availableEntries).parseFromString(s, s"disambiguator adder ${i + 1}").recoverWithBadRequest).traverseTry
        } yield definition.withDisambiguatorAdders(newDisambiguatorAdders)
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot set disambiguator adders of ${entry.getClass.getName}"))
    }
  }

  @PutMapping(value = Array("/attributes"), produces = Array("application/json;charset=UTF-8"))
  def editAttributes(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) newAttributes: Seq[String]
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (definition: ExpressionDefinitionEntry, _) =>
        Success(definition.withAttributes(newAttributes))
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot set attributes of ${entry.getClass.getName}"))
    }
  }

  @PutMapping(value = Array("/shorthand"), produces = Array("application/json;charset=UTF-8"))
  def editShorthand(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) newShorthand: String
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (definition: ExpressionDefinitionEntry, _) =>
        Success(definition.withShorthand(getOptionalString(newShorthand)))
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot set shorthand of ${entry.getClass.getName}"))
    }
  }

  @PutMapping(value = Array("/format"), produces = Array("application/json;charset=UTF-8"))
  def editFormat(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) rawNewFormatText: String
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (definition: ExpressionDefinitionEntry, _) =>
        val format = getOptionalString(rawNewFormatText) match {
          case Some(newFormatText) =>
            Format.parserForExpressionDefinition(definition.baseSymbol, definition.boundVariableNames, definition.componentTypes).parseFromString(newFormatText, "format").recoverWithBadRequest
          case None =>
            Format.default(definition.boundVariableNames, definition.componentTypes).recoverWithBadRequest
        }
        format.map(definition.withFormat)
      case (definition: TypeDefinition, _) =>
        for {
          newFormatText <- getMandatoryString(rawNewFormatText, "format")
          qualifier <- definition.defaultQualifier.orBadRequest("Cannot update format on type with no qualifier")
          format <- Format.parserForTypeDefinition(qualifier.variableDefinitions).parseFromString(newFormatText, "format").recoverWithBadRequest
        } yield definition.withFormat(format)
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot set attributes of ${entry.getClass.getName}"))
    }
  }

  @PutMapping(value = Array("/mainVariableDefinition"), produces = Array("application/json;charset=UTF-8"))
  def editMainVariableDefinition(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) newMainVariableDefinitionText: String
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (entry: ChapterEntry.HasMainVariable, _) =>
        getSimpleVariableDefinition(newMainVariableDefinitionText, "main variable definition").map(entry.withMainVariableDefinition)
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot set main term variable of ${entry.getClass.getName}"))
    }
  }

  @PutMapping(value = Array("/firstVariable"), produces = Array("application/json;charset=UTF-8"))
  def editFirstVariableDefinition(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) newVariableDefinitionText: String
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (entry: TypeRelationDefinition, _) =>
        getSimpleVariableDefinition(newVariableDefinitionText, "main variable definition").map(d => entry.copy(firstVariable = d)(entry.firstDeterminingQualifiers, entry.secondDeterminingQualifiers))
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot set main term variable of ${entry.getClass.getName}"))
    }
  }

  @PutMapping(value = Array("/secondVariable"), produces = Array("application/json;charset=UTF-8"))
  def editSecondVariableDefinition(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) newVariableDefinitionText: String
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (entry: TypeRelationDefinition, _) =>
        getSimpleVariableDefinition(newVariableDefinitionText, "main variable definition").map(d => entry.copy(secondVariable = d)(entry.firstDeterminingQualifiers, entry.secondDeterminingQualifiers))
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot set main term variable of ${entry.getClass.getName}"))
    }
  }

  @PutMapping(value = Array("/definingStatement"), produces = Array("application/json;charset=UTF-8"))
  def editDefiningStatement(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) newDefiningStatementText: String
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (entry: ChapterEntry.HasDefiningStatement, availableEntries) =>
        for {
          _ <- checkDefinitionNotUsed(entry)
          expressionParsingContext = entry.definingStatementParsingContext(availableEntries)
          newDefiningStatement <- Statement.parser(expressionParsingContext).parseFromString(newDefiningStatementText, "new defining statement").recoverWithBadRequest
        } yield entry.withDefiningStatement(newDefiningStatement)
      case (entry, _) =>
        Failure(BadRequestException(s"Cannot set defining statement of ${entry.getClass.getName}"))
    }
  }

  /** Sets the value of a term that's defined by equality. */
  @PutMapping(value = Array("/value"), produces = Array("application/json;charset=UTF-8"))
  def editTermValue(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody(required = false) newValue: String
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (term @ TermDefinitionEntry.WithDefinition(_: TermDefinitionEntry.Equality), availableEntries) =>
        for {
          newDefinition <- getTermDefinitionByEquality(newValue, term.componentTypes)(availableEntries)
          _ <- checkTermDefinitionCanChange(term, newDefinition)
        } yield term.withDefinition(newDefinition)
      case (entry, _) =>
        Failure(BadRequestException(s"${entry.name} is not a term defined by equality"))
    }
  }

  /** Sets the property, and its justification, of a term that's defined by a property. */
  @PutMapping(value = Array("/property"), produces = Array("application/json;charset=UTF-8"))
  def editTermProperty(
    @PathVariable("bookKey") bookKey: String,
    @PathVariable("chapterKey") chapterKey: String,
    @PathVariable("entryKey") entryKey: String,
    @RequestBody newProperty: EntryController.TermPropertyModel
  ): ResponseEntity[_] = {
    modifyEntryWithReplacement(bookKey, chapterKey, entryKey) {
      case (term @ TermDefinitionEntry.WithDefinition(_: TermDefinitionEntry.Property), availableEntries) =>
        for {
          newDefinition <- getTermDefinitionByProperty(newProperty.definition, newProperty.justification, term.componentTypes, term.premises)(availableEntries)
          _ <- checkTermDefinitionCanChange(term, newDefinition)
        } yield term.withDefinition(newDefinition)
      case (entry, _) =>
        Failure(BadRequestException(s"${entry.name} is not a term defined by a property"))
    }
  }

  private def getJustificationLinks(entry: ChapterEntry.HasJustifications, entryWithContext: EntryWithContext): Seq[models.InferenceSummary] = {
    entry.justifications.map(_.inference).distinctBy(_.id).flatMap { inference =>
      BookService.getInferenceLinks(Set(inference), entryWithContext.globalContext).get(inference.id)
    }
  }

  private def checkDefinitionNotUsed(entry: ChapterEntry): Try[Unit] = {
    bookService.globalContext.allEntries
      .find(e => GetReferencedInferences(e).exists(entry.inferences.contains))
      .badRequestIfDefined(entryUsing => "Cannot set defining statement - is already depended on by " + entryUsing.entry.name)
  }
  // If only the justification is changing, then the inferences others may depend on stay the same
  private def checkTermDefinitionCanChange(term: TermDefinitionEntry, newDefinition: TermDefinitionEntry.Definition): Try[Unit] = {
    if (newDefinition.predicate == term.definitionPredicate) Success(()) else checkDefinitionNotUsed(term)
  }

  case class Changes(changedEntries: Map[ChapterEntry, ChapterEntry], changedDefinitions: Map[ExpressionDefinition, ExpressionDefinition]) {
    def addChangedEntry(oldEntry: ChapterEntry, newEntry: ChapterEntry): Changes = {
      copy(changedEntries = changedEntries + (oldEntry -> newEntry))
    }
    def addChangedDefinition(oldDefinition: ExpressionDefinition, newDefinition: ExpressionDefinition): Changes = {
      copy(changedDefinitions = changedDefinitions + (oldDefinition -> newDefinition))
    }
  }

  private def replaceDefinitionsInEntry(entry: ChapterEntry, changes: Changes, updatedEntryWithContext: EntryWithContext): ChapterEntry = {
    try {
      entry.replaceDefinitions(changes.changedEntries, changes.changedDefinitions, updatedEntryWithContext)
    } catch {
      case MissingAttributeException(attribute) =>
        throw BadRequestException(s"""Cannot make this change: "${entry.name}" needs a definition with the '$attribute' attribute""")
    }
  }

  private def replaceEntryInBooks(globalContext: GlobalContext, oldEntry: ChapterEntry, newEntry: ChapterEntry): Seq[Book] = {
    globalContext.booksWithContexts.mapFoldWithPrevious[Changes, Book](Changes(Map.empty, Map.empty)) { case (changes, previousBooks, bookToModify) =>
      bookToModify.chaptersWithContexts.mapFoldWithPrevious[Changes, Chapter](changes) { case (changes, previousChapters, chapterToModify) =>
        chapterToModify.entriesWithContexts.mapFoldWithPrevious[Changes, ChapterEntry](changes) { case (changes, previousEntries, entryWithContextToModify) =>
          val entryToModify = entryWithContextToModify.entry
          val chapterWithEntry = chapterToModify.chapter.setEntries(previousEntries.toList)
          val bookWithEntry = bookToModify.book.setChapters(previousChapters.toList :+ chapterWithEntry)
          val updatedEntryWithContext = entryWithContextToModify.copy(
            chapterWithContext = chapterToModify.copy(
              chapter = chapterWithEntry,
              bookWithContext = bookToModify.copy(
                book = bookWithEntry,
                globalContext = globalContext.copy(booksWithKeys = ListWithKeys(previousBooks.toList :+ bookWithEntry)))))
          val modifiedEntry = if (entryToModify == oldEntry) newEntry else replaceDefinitionsInEntry(entryToModify, changes, updatedEntryWithContext)
          val changesWithEntry = changes.addChangedEntry(entryToModify, modifiedEntry)
          val changesWithExpressionDefinitions = AvailableEntries.getStatementDefinitionFromEntry(entryToModify) match {
            case Some(old) =>
              changesWithEntry.addChangedDefinition(old, AvailableEntries.getStatementDefinitionFromEntry(modifiedEntry).get)
            case None =>
              entryToModify.asOptionalInstanceOf[TermDefinitionEntry] match {
                case Some(old) =>
                  changesWithEntry.addChangedDefinition(old, modifiedEntry.asInstanceOf[TermDefinitionEntry])
                case None =>
                  changesWithEntry
              }
          }
          (changesWithExpressionDefinitions, modifiedEntry)
        }.mapRight(newEntries => chapterToModify.chapter.setEntries(newEntries.toList))
      }.mapRight(newChapters => bookToModify.book.setChapters(newChapters.toList))
    }._2
  }

  private def modifyEntryWithReplacement(bookKey: String, chapterKey: String, entryKey: String)(f: (ChapterEntry, AvailableEntries) => Try[ChapterEntry]): ResponseEntity[_] = {
    bookService.modifyBooks[FWithValue[Try, ChapterEntry]#Type](globalContext => {
      for {
        oldEntryWithContext <- globalContext.findEntry[ChapterEntry](bookKey, chapterKey, entryKey)
        newEntry <- f(oldEntryWithContext.entry, oldEntryWithContext.availableEntries)
        newBooks <- Try(replaceEntryInBooks(globalContext, oldEntryWithContext.entry, newEntry))
      } yield (newBooks, newEntry)
    }).flatMap { case (globalContext, newEntry) =>
      for {
        chapterWithContext <- globalContext.findChapter(bookKey, chapterKey)
        newEntryWithContext <- chapterWithContext.entriesWithContexts.find(_.entry == newEntry).orException(new Exception("Couldn't find new entry"))
        props = Map("entry" -> newEntry, "url" -> BookService.getEntryUrl(newEntryWithContext))
      } yield props
    }.toResponseEntity
  }
}

object EntryController {
  case class TermPropertyModel(definition: String, justification: String)
}
