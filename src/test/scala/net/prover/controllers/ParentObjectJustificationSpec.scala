package net.prover.controllers

import net.prover.controllers.ChapterController.{NewPropertyDefinitionModel, NewRelatedObjectDefinitionModel}
import net.prover.model.*
import net.prover.model.TestDefinitions.*
import net.prover.model.definitions.Qualifier
import net.prover.model.entries.*
import net.prover.model.expressions.Statement
import net.prover.model.proof.Step
import net.prover.theorems.GetReferencedInferences
import org.specs2.matcher.Matcher
import org.springframework.http.{HttpStatus, ResponseEntity}

import scala.util.Try

class ParentObjectJustificationSpec extends ControllerSpec with InMemoryBooks {
  private val operation = TypeDefinition("operation", "f", None, None, Equals(a, a))
  private val operationOn = TypeQualifierDefinition("on", operation, Qualifier(Seq("A"), Format.Explicit("on A", Seq("A"), true, true)), None, Equals(a, b), ConjunctionDefinition)(Some(Equals))
  private val conditions = ParentTypeConditions(operation, None, None, None, ConjunctionDefinition)
  private val conditionsOn = ParentTypeConditions(operation, Some(operationOn), None, None, ConjunctionDefinition)
  private val idempotent = PropertyDefinitionOnType("idempotent", conditions, None, Equals(a, a))(Nil)
  private val identity = RelatedObjectDefinition("identity", "e", conditions, None, ElementOf(a, b))(Nil)
  private val top = RelatedObjectDefinition("top", "t", conditionsOn, None, ElementOf(a, c))(Nil)

  // The operation is t0 in the theorem, but t1 in the definition of a related object
  private val identitiesAreUnique = createInference("Identities Are Unique", Seq(operation(a), identity(b, a), identity(c, a)), Equals(b, c))
  private val topsAreUnique = createInference("Tops Are Unique", Seq(operation(a), operationOn(a, d), top(b, a, d), top(c, a, d)), Equals(b, c))

  private val orderedEntries: Seq[ChapterEntry] = addTermPrerequisites(Seq(
    Implication, Negation, Conjunction, Equivalence, ForAllDefinition, ExistsDefinition, Equals, ExistsUniqueDefinition, ElementOf,
    EmptySetDefinition, Singleton, specification, modusPonens, extractLeftConjunct, extractRightConjunct,
    operation, operationOn, idempotent, identity, top))

  private class ParentObjectBooks(additionalEntries: ChapterEntry*) extends Books(orderedEntries ++ additionalEntries) {
    val chapterController = new ChapterController(bookService)
    def createProperty(justifications: String, objects: String = "identity", qualifier: String = "", definition: String = "∈ e f"): ResponseEntity[_] = {
      chapterController.createPropertyDefinition(bookKey, chapterKey, NewPropertyDefinitionModel("invertible", "operation", qualifier, objects, justifications, "", definition, "", ""))
    }
    def createRelatedObject(justifications: String): ResponseEntity[_] = {
      chapterController.createRelatedObjectDefinition(bookKey, chapterKey, NewRelatedObjectDefinitionModel("inverter", "i", "operation", "on", "identity", justifications, "", "∈ e i"))
    }
    def deleteEntry(name: String): ResponseEntity[_] = chapterController.deleteEntry(bookKey, chapterKey, getEntryKey(name))
    def getProperty: PropertyDefinitionOnType = getEntry("invertible").entry.asInstanceOf[PropertyDefinitionOnType]
    def getRelatedObject: RelatedObjectDefinition = getEntry("inverter").entry.asInstanceOf[RelatedObjectDefinition]
  }
  private def beSuccessfulResponse: Matcher[ResponseEntity[_]] = beLike { case response => response.getStatusCode must beEqualTo(HttpStatus.OK) }
  private def beBadRequestWithMessage(message: String): Matcher[ResponseEntity[_]] = beLike { case response =>
    response.getStatusCode must beEqualTo(HttpStatus.BAD_REQUEST)
    response.getBody.toString must contain(message)
  }

  private def isJustifiedBy(conditions: ParentTypeConditions, objectDefinition: RelatedObjectDefinition, premises: Seq[Statement], conclusion: Statement): Boolean = {
    val inference = createInference("Inference", premises, conclusion)
    given AvailableEntries = createAvailableEntries(orderedEntries :+ inference)
    conditions.withParentObjects(Seq(objectDefinition))((_, requirement) => Justification.find(inference.id, requirement)).isSuccess
  }

  "a justification for a parent object" should {
    "be a theorem that any two are equal" in {
      isJustifiedBy(conditions, identity, identitiesAreUnique.premises, identitiesAreUnique.conclusion) must beTrue
    }
    "be allowed to have a stricter parent in the definition than in the theorem" in {
      isJustifiedBy(conditionsOn, identity, identitiesAreUnique.premises, identitiesAreUnique.conclusion) must beTrue
    }
    "be allowed to combine or omit premises, or use other variables" in {
      isJustifiedBy(conditions, identity, Seq(Conjunction(Conjunction(operation(c), identity(a, c)), identity(b, c))), Equals(a, b)) must beTrue
      isJustifiedBy(conditions, identity, Seq(identity(c, a), identity(b, a)), Equals(b, c)) must beTrue
    }
    "be allowed to prove more than necessary" in {
      isJustifiedBy(conditions, identity, identitiesAreUnique.premises, Conjunction(Equals(a, a), Equals(b, c))) must beTrue
    }
    "be allowed to use the parent's qualifier if the definition has it" in {
      isJustifiedBy(conditionsOn, identity, Seq(operation(a), operationOn(a, d), identity(b, a), identity(c, a)), Equals(b, c)) must beTrue
      isJustifiedBy(conditionsOn, top, topsAreUnique.premises, topsAreUnique.conclusion) must beTrue
      isJustifiedBy(conditions, identity, Seq(operation(a), operationOn(a, d), identity(b, a), identity(c, a)), Equals(b, c)) must beFalse
    }
    "not have other premises" in {
      isJustifiedBy(conditions, identity, identitiesAreUnique.premises :+ idempotent(a), Equals(b, c)) must beFalse
    }
    "not be for identities of different parents" in {
      isJustifiedBy(conditions, identity, Seq(identity(b, a), identity(c, b)), Equals(b, c)) must beFalse
    }
    "not prove something other than that they're equal" in {
      isJustifiedBy(conditions, identity, identitiesAreUnique.premises, Equals(b, a)) must beFalse
      isJustifiedBy(conditions, identity, identitiesAreUnique.premises, ElementOf(b, c)) must beFalse
      isJustifiedBy(conditions, identity, identitiesAreUnique.premises, Equals(b, b)) must beFalse
    }
    "not be for an object whose qualifier the definition doesn't share" in {
      isJustifiedBy(conditions, top, topsAreUnique.premises, topsAreUnique.conclusion) must beFalse
      isJustifiedBy(conditions, top, Nil, Equals(a, b)) must beFalse
    }
  }

  "creating a definition in terms of a parent object" should {
    "store the justification of a property" in {
      val books = new ParentObjectBooks(identitiesAreUnique)
      books.createProperty(identitiesAreUnique.id) must beSuccessfulResponse
      books.getProperty.justifications must beEqualTo(Seq(Justification(identitiesAreUnique.summary)))
    }
    "store the justification of a related object, and put the new object's variable first" in {
      val books = new ParentObjectBooks(identitiesAreUnique)
      books.createRelatedObject(identitiesAreUnique.id) must beSuccessfulResponse
      val e = TermVariablePlaceholder("e", 3)
      val inverter = books.getRelatedObject
      val definition = inverter.parentObjectsDefinition.get
      inverter.justifications must beEqualTo(Seq(Justification(identitiesAreUnique.summary)))
      definition.constructionInference.premises must beEqualTo(Seq(Conjunction(operation(b), operationOn(b, c)), identity(e, b), ElementOf(e, a)))
      definition.deconstructionInference.premises must beEqualTo(Seq(inverter(a, b, c), identity(e, b)))
      definition.deconstructionInference.conclusion must beEqualTo(ElementOf(e, a))
    }
    "require a valid justification for each object" in {
      val books = new ParentObjectBooks(identitiesAreUnique, topsAreUnique)
      books.createProperty("") must beBadRequestWithMessage("expected 1, got 0")
      books.createProperty(s"${identitiesAreUnique.id} ${identitiesAreUnique.id}") must beBadRequestWithMessage("expected 1, got 2")
      books.createProperty("", objects = "identity top", qualifier = "on") must beBadRequestWithMessage("expected 2, got 0")
      books.createProperty(topsAreUnique.id) must beBadRequestWithMessage("'Tops Are Unique' does not justify this definition - it must prove that any two choices of identity are equal")
      books.createProperty(s"${topsAreUnique.id} ${identitiesAreUnique.id}", objects = "identity top", qualifier = "on") must beBadRequestWithMessage("does not justify this definition")
      books.createProperty(s"${identitiesAreUnique.id} ${topsAreUnique.id}", objects = "identity top", qualifier = "on", definition = "∈ e t") must beSuccessfulResponse
    }
    "need no justification without any objects" in {
      new ParentObjectBooks().createProperty("", objects = "", definition = "= f f") must beSuccessfulResponse
    }
  }

  "a definition in terms of a parent object" should {
    def createDefinition(justifications: Axiom*): PropertyDefinitionOnType = {
      val books = new ParentObjectBooks(justifications: _*)
      books.createProperty(justifications.head.id)
      books.getProperty
    }
    def reparse(entry: ChapterEntry, precedingEntries: ChapterEntry*): ChapterEntry = {
      given AvailableEntries = createAvailableEntries(orderedEntries ++ precedingEntries)
      ChapterEntry.parser.parseAndDiscard(entry.serializedLines.mkString("\n"))
    }
    "be parsed and serialized" in {
      val definition = createDefinition(identitiesAreUnique)
      definition.serializedLines must contain(s"  justification (${identitiesAreUnique.id})")
      reparse(definition, identitiesAreUnique) must beEqualTo(definition)
    }
    "be parsed and serialized when justified by an extraction" in {
      val uniqueAndMore = createInference("Identities Are Unique and More", identitiesAreUnique.premises, Conjunction(Equals(a, a), Equals(b, c)))
      val definition = createDefinition(uniqueAndMore)
      definition.justifications.head.extraction must beSome
      reparse(definition, uniqueAndMore) must beEqualTo(definition)
    }
    "be parsed and serialized with several objects" in {
      val books = new ParentObjectBooks(identitiesAreUnique, topsAreUnique)
      books.createProperty(s"${identitiesAreUnique.id} ${topsAreUnique.id}", objects = "identity top", qualifier = "on", definition = "∈ e t")
      val e = TermVariablePlaceholder("e", 2)
      val t = TermVariablePlaceholder("t", 3)
      reparse(books.getProperty, identitiesAreUnique, topsAreUnique) must beEqualTo(books.getProperty)
      books.getProperty.parentObjectsDefinition.get.deconstructionInference.conclusion must beEqualTo(ElementOf(e, t))
    }
    "not be parsed without its justification" in {
      val definition = createDefinition(identitiesAreUnique)
      val unjustifiedLines = definition.serializedLines.filterNot(_.contains("justification"))
      given AvailableEntries = createAvailableEntries(orderedEntries :+ identitiesAreUnique)
      Try(ChapterEntry.parser.parseAndDiscard(unjustifiedLines.mkString("\n"))) must beFailedTry
      reparse(definition) must throwAn[Exception]
    }
    "stop its justification from being deleted" in {
      val definition = createDefinition(identitiesAreUnique)
      val books = new ParentObjectBooks(identitiesAreUnique, definition)
      books.deleteEntry("Identities Are Unique").getStatusCode must beEqualTo(HttpStatus.BAD_REQUEST)
      GetReferencedInferences(books.getEntry("invertible")).map(_.id) must beEqualTo(Set(identitiesAreUnique.id))
    }
    "only be complete if its justification is" in {
      val incompleteUniqueness = Theorem(identitiesAreUnique.name, identitiesAreUnique.variableDefinitions, identitiesAreUnique.premises, identitiesAreUnique.conclusion,
        Seq(Theorem.Proof(Seq(Step.TargetStep(identitiesAreUnique.conclusion)))))
      val definition = createDefinition(identitiesAreUnique)
      def areInferencesComplete(books: Books): Seq[Boolean] = {
        definition.parentObjectsDefinition.get.inferences.map(books.globalContext.definitions.isInferenceComplete)
      }
      areInferencesComplete(new ParentObjectBooks(identitiesAreUnique, definition)) must beEqualTo(Seq(true, true))
      areInferencesComplete(new ParentObjectBooks(incompleteUniqueness, definition)) must beEqualTo(Seq(false, false))
    }
    "only be refreshed if an inference was renamed" in {
      val definition = createDefinition(identitiesAreUnique)
      definition.refreshDerivedContext(createAvailableEntries(orderedEntries :+ identitiesAreUnique)) must be(definition)
      val refreshed = definition.refreshDerivedContext(createAvailableEntries(orderedEntries :+ identitiesAreUnique.copy(name = "Renamed")))
      refreshed.justifications.map(_.inference.name) must beEqualTo(Seq("Renamed"))
    }
  }
}
