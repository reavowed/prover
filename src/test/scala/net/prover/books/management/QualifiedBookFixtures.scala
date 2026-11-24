package net.prover.books.management

import net.prover.StepBuilderHelper
import net.prover.books.keys.ListWithKeys
import net.prover.books.model.Book
import net.prover.entries.GlobalContext
import net.prover.model.TestDefinitions.*
import net.prover.model.entries.{ChapterEntry, PropertyDefinitionOnType, Theorem, TypeQualifierDefinition}
import net.prover.model.proof.{Premise, Step}
import net.prover.model.{Chapter, Substitutions, TermVariablePlaceholder, VariableDefinitions}

/**
  * In-memory books built from the test universe's entries, for testing updates that affect the inferences generated
  * from qualifiers - based on the commutative property, which gets "on A" versions from the binary operation qualifier.
  */
trait QualifiedBookFixtures extends StepBuilderHelper {
  protected val f = TermVariablePlaceholder("f", 0)
  protected val A = TermVariablePlaceholder("A", 1)

  // The test universe's entries in their usual order, which has the "on" qualifier before the commutative property
  protected val defaultEntries: Seq[ChapterEntry] = defaultAvailableEntries.allEntries
  // Commutative as it would be created without its qualifiers being worked out, e.g. by the "add property" endpoint
  protected val staleCommutative: PropertyDefinitionOnType = Commutative.copy()(Nil)

  private val qualifiedDeconstruction = Commutative.qualifiedVersions.head.deconstruction.inference
  protected val citingTheorem: Theorem = {
    given VariableDefinitions = getVariableDefinitions(Nil, Seq(f -> 0, A -> 0))
    Theorem(
      "Uses Commutative on A",
      summon[VariableDefinitions],
      qualifiedDeconstruction.premises,
      qualifiedDeconstruction.conclusion,
      Seq(Theorem.Proof(Seq(Step.AssertionStep(
        qualifiedDeconstruction.conclusion,
        qualifiedDeconstruction.summary,
        qualifiedDeconstruction.premises.map(Premise.Pending),
        Substitutions(Nil, Seq(f, A)))))))
  }

  // `f is a function from A × A → B ⊢ baseSet(f) = A`, which proves the binary operation qualifier's definition from the
  // qualified definition of a binary operation
  protected val baseSetOfProductFunction = {
    val B = TermVariablePlaceholder("B", 2)
    createInference("Base Set of Product Function", Seq(Conjunction(Function(f), FunctionFrom(f, Product(A, A), B))), Equals(BaseSet(f), A))
  }
  protected def withBeforeQualifier(entries: Seq[ChapterEntry], entry: ChapterEntry): Seq[ChapterEntry] = {
    entries.flatMap(e => if (e eq BinaryOperationOn) Seq(entry, e) else Seq(e))
  }
  protected def binaryOperationOnIn(books: ListWithKeys[Book]): TypeQualifierDefinition = {
    books.list.flatMap(_.chaptersWithKeys.list).flatMap(_.entriesWithKeys.list).collect { case q: TypeQualifierDefinition if q == BinaryOperationOn => q }.head
  }

  protected def books(entries: Seq[ChapterEntry]): ListWithKeys[Book] = {
    ListWithKeys(List(Book("Test Book", Nil, ListWithKeys(List(Chapter("Test Chapter", "", ListWithKeys(entries.toList)))))))
  }
  protected def context(entries: Seq[ChapterEntry]): GlobalContext = GlobalContext(books(entries))
  protected def withEntry(entries: Seq[ChapterEntry], entry: ChapterEntry, replacing: ChapterEntry): Seq[ChapterEntry] = entries.map(e => if (e eq replacing) entry else e)
  protected def without(entries: Seq[ChapterEntry], removed: ChapterEntry): Seq[ChapterEntry] = entries.filter(_ ne removed)
  // Moves the "on" qualifier to just after the commutative property
  protected def withQualifierAfterCommutative(entries: Seq[ChapterEntry]): Seq[ChapterEntry] = {
    without(entries, BinaryOperationOn).flatMap(e => if (e eq Commutative) Seq(e, BinaryOperationOn) else Seq(e))
  }
  protected def commutativeIn(books: ListWithKeys[Book]): PropertyDefinitionOnType = {
    books.list.flatMap(_.chaptersWithKeys.list).flatMap(_.entriesWithKeys.list).collect { case p: PropertyDefinitionOnType if p.symbol == "commutative" => p }.head
  }
  protected def qualifiersOfCommutativeIn(books: ListWithKeys[Book]): Seq[ChapterEntry] = commutativeIn(books).qualifiedVersions.map(_.qualifier)
}
