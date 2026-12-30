package net.prover.controllers

import net.prover.exceptions.BadRequestException
import net.prover.model.*
import net.prover.model.TestDefinitions.*
import net.prover.model.definitions.Qualifier
import net.prover.model.entries.*
import net.prover.model.proof.Step
import org.specs2.execute.Result
import org.springframework.http.HttpStatus

class EntryAttributesSpec extends ControllerSpec with InMemoryBooks {
  private val operation = TypeDefinition("operation", "f", None, None, φ)
  private val operationOn = TypeQualifierDefinition("on", operation, Qualifier(Seq("A"), Format.Explicit("on A", Seq("A"), true, true)), None, φ, ConjunctionDefinition)(Some(Equals))
  private val parentConditions = ParentTypeConditions(operation, None, None, None, ConjunctionDefinition)
  private val symmetric = PropertyDefinitionOnType("symmetric", parentConditions, None, φ)(Nil)
  private val identity = RelatedObjectDefinition("identity", "e", parentConditions, None, φ)(Nil)
  private val identitiesAreUnique = createInference("Identities Are Unique", Seq(identity(b, a), identity(c, a)), Equals(b, c))
  private val invertible = PropertyDefinitionOnType(
    "invertible",
    parentConditions.copy(requiredParentObjects = Some(RequiredParentObjects(Seq(RequiredParentObject(identity, Justification(identitiesAreUnique.summary)))))),
    None,
    φ)(Nil)
  private val relation = TypeRelationDefinition("extends", operation, operation, "f", "g", "extends", None, φ, ConjunctionDefinition)(Nil, Nil)
  private val generalizingTheorem = Theorem("Generalizing", VariableDefinitions.empty, Nil, ForAll("x")(Equals($, $)), Seq(Theorem.Proof(Seq(
    Step.GeneralizationStep("x", Seq(Step.TargetStep(Equals($, $))), GeneralizationDefinition)))))
  private val deducingTheorem = Theorem("Deducing", getVariableDefinitions(Seq(φ -> 0), Nil), Nil, Implication(φ, φ), Seq(Theorem.Proof(Seq(
    Step.DeductionStep(φ, Seq(Step.TargetStep(φ)), DeductionDefinition)))))

  private val statementDefinitions: Seq[ChapterEntry] = Seq(Implication, Negation, Conjunction, Equivalence, ForAllDefinition, ExistsDefinition, Equals, ExistsUniqueDefinition)

  private def checkAttributeCannotBeRemoved(definition: String, attribute: String, dependentEntry: ChapterEntry, otherEntries: ChapterEntry*): Result = {
    val books = new Books(statementDefinitions ++ otherEntries :+ dependentEntry)
    val contextBeforeEdit = books.globalContext
    val response = new EntryController(books.bookService).editAttributes(books.bookKey, books.chapterKey, books.getEntryKey(definition), Nil)
    response.getStatusCode must beEqualTo(HttpStatus.BAD_REQUEST)
    response.getBody must beEqualTo(s"""Cannot make this change: "${dependentEntry.name}" needs a definition with the '$attribute' attribute""")
    books.globalContext must beTheSameAs(contextBeforeEdit)
  }

  "removing an attribute" should {
    "be rejected if a property with related objects needs equality" in {
      val books = new Books(statementDefinitions ++ Seq(operation, identity, identitiesAreUnique, invertible))
      val contextBeforeEdit = books.globalContext
      new EntryController(books.bookService).editAttributes(books.bookKey, books.chapterKey, books.getEntryKey("="), Nil) must
        throwA(BadRequestException("""Cannot make this change: the definition of "invertible" would be invalid: Definition in terms of a related object is not possible without equality"""))
      books.globalContext must beTheSameAs(contextBeforeEdit)
    }
    "be rejected if a proof needs generalization" in {
      checkAttributeCannotBeRemoved("∀", "generalization", generalizingTheorem)
    }
    "be rejected if a proof needs deduction" in {
      checkAttributeCannotBeRemoved("→", "deduction", deducingTheorem)
    }
    "be rejected if a qualifier needs conjunction" in {
      checkAttributeCannotBeRemoved("∧", "conjunction", operationOn, operation)
    }
    "be rejected if a property needs conjunction" in {
      checkAttributeCannotBeRemoved("∧", "conjunction", symmetric, operation)
    }
    "be rejected if a related object needs conjunction" in {
      checkAttributeCannotBeRemoved("∧", "conjunction", identity, operation)
    }
    "be rejected if a type relation needs conjunction" in {
      checkAttributeCannotBeRemoved("∧", "conjunction", relation, operation)
    }
    "be allowed if nothing needs it" in {
      val books = new Books(statementDefinitions)
      val response = new EntryController(books.bookService).editAttributes(books.bookKey, books.chapterKey, books.getEntryKey("∃!"), Nil)
      response.getStatusCode must beEqualTo(HttpStatus.OK)
      books.getEntry("∃!").entry.asInstanceOf[ExpressionDefinitionEntry].attributes must beEmpty
    }
  }
}
