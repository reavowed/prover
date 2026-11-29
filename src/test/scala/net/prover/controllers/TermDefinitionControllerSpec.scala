package net.prover.controllers

import com.fasterxml.jackson.databind.JsonMappingException
import net.prover.WebMvcConfiguration
import net.prover.controllers.ChapterController.{NewTermDefinitionModel, NewTheoremModel}
import net.prover.controllers.EntryController.TermPropertyModel
import net.prover.model.*
import net.prover.model.TestDefinitions.*
import net.prover.model.entries.{Axiom, ChapterEntry, TermDefinitionEntry, TermJustification, Theorem}
import net.prover.model.expressions.Statement
import net.prover.model.proof.Step
import net.prover.theorems.GetReferencedInferences
import org.specs2.matcher.Matcher
import org.springframework.http.{HttpStatus, ResponseEntity}

import scala.util.Try

class TermDefinitionControllerSpec extends ControllerSpec with InMemoryBooks {
  private val predicate = ElementOf($, Naturals)
  private val exists = createInference("Natural Exists", Nil, Exists("n")(predicate))
  private val existsAlternative = createInference("Natural Exists Uniquely", Nil, ExistsUnique("n")(predicate))
  private val existsAndMore = createInference("Natural Exists and More", Nil, Conjunction(Equals(a, a), Exists("n")(predicate)))
  private def createTheoremWithUnprovedConclusion(axiom: Axiom): Theorem = {
    Theorem(axiom.name, axiom.variableDefinitions, axiom.premises, axiom.conclusion, Seq(Theorem.Proof(Seq(Step.TargetStep(axiom.conclusion)))))
  }
  private val incompleteExists = createTheoremWithUnprovedConclusion(exists)

  private def createTermWithJustification(justification: TermJustification): TermDefinitionEntry = {
    simpleTermDefinition("N", Nil, Format.default(0)).withDefinition(TermDefinitionEntry.Property(predicate, Some(justification)))
  }
  private val justifiedTerm = createTermWithJustification(TermJustification(exists.summary))
  private val equalTerm = simpleTermDefinition("Z", Nil, Format.default(0), Nil, Equals($, EmptySet))
  private val usesTerm = Theorem("Uses N", VariableDefinitions.empty, Nil, ElementOf(justifiedTerm(), Naturals), Seq(Theorem.Proof(Seq(
    Step.AssertionStep(ElementOf(justifiedTerm(), Naturals), justifiedTerm.definitionInference.summary, Nil, Substitutions(Nil, Nil))))))

  // Unlike the default entries, these come after everything they use, as they would in real books. Editing an entry
  // updates each of the entries after it in turn, so relies on this.
  private val orderedEntries: Seq[ChapterEntry] = Seq(
    Implication, Negation, Conjunction, Equivalence, ForAllDefinition, ExistsDefinition, Equals, ExistsUniqueDefinition, ElementOf,
    BlankDefinition.definition.associatedChapterEntry, EmptySetDefinition, Singleton, NaturalsDefinition, IntegersDefinition,
    specification, modusPonens, extractLeftConjunct, extractRightConjunct)

  private class TermBooks(additionalEntries: ChapterEntry*) extends Books(orderedEntries ++ additionalEntries) {
    val chapterController = new ChapterController(bookService)
    val entryController = new EntryController(bookService)
    val theoremController = new TheoremController(bookService)

    def getTermDefinition(name: String): TermDefinitionEntry = getEntry(name).entry.asInstanceOf[TermDefinitionEntry]
    private def createTermDefinition(definition: NewTermDefinitionModel.Definition, components: String, premises: Seq[String]): ResponseEntity[_] = {
      chapterController.createTermDefinition(bookKey, chapterKey, NewTermDefinitionModel("New", components, "", "", "", premises, definition, "", ""))
    }
    def createTermDefinitionByEquality(value: String, components: String = ""): ResponseEntity[_] = {
      createTermDefinition(NewTermDefinitionModel.Equality(value), components, Nil)
    }
    def createTermDefinitionByProperty(predicate: String, justification: String, components: String = "", premises: Seq[String] = Nil): ResponseEntity[_] = {
      createTermDefinition(NewTermDefinitionModel.Property(predicate, justification), components, premises)
    }
    def editTermProperty(name: String, definition: String, justification: String): ResponseEntity[_] = {
      entryController.editTermProperty(bookKey, chapterKey, getEntryKey(name), TermPropertyModel(definition, justification))
    }
    def editTermValue(name: String, value: String): ResponseEntity[_] = entryController.editTermValue(bookKey, chapterKey, getEntryKey(name), value)
    def deleteEntry(name: String): ResponseEntity[_] = chapterController.deleteEntry(bookKey, chapterKey, getEntryKey(name))
    def isInferenceComplete(inference: Inference): Boolean = globalContext.definitions.isInferenceComplete(inference)
  }

  private def beSuccessfulResponse: Matcher[ResponseEntity[_]] = beLike { case response => response.getStatusCode must beEqualTo(HttpStatus.OK) }
  private def beBadRequestWithMessage(message: String): Matcher[ResponseEntity[_]] = beLike { case response =>
    response.getStatusCode must beEqualTo(HttpStatus.BAD_REQUEST)
    response.getBody.toString must contain(message)
  }

  "the model for a new term" should {
    def parseDefinitionModel(definition: String): NewTermDefinitionModel.Definition = {
      val json = s"""{"symbol": "New", "components": "", "disambiguator": "", "name": "", "format": "", "premises": ["∈ a ℕ"], "definition": $definition, "shorthand": "", "attributes": ""}"""
      (new WebMvcConfiguration).objectMapper.readValue(json, classOf[NewTermDefinitionModel]).definition
    }
    "be parsed according to the type of the definition" in {
      parseDefinitionModel("""{"type": "equality", "value": "∅"}""") must beEqualTo(NewTermDefinitionModel.Equality("∅"))
      parseDefinitionModel("""{"type": "property", "predicate": "∈ _ ℕ", "justification": "id"}""") must beEqualTo(NewTermDefinitionModel.Property("∈ _ ℕ", "id"))
    }
    "not be parsed if the type is unknown or missing, or has the other type's fields" in {
      parseDefinitionModel("""{"type": "other", "value": "∅"}""") must throwA[JsonMappingException]
      parseDefinitionModel("""{"value": "∅"}""") must throwA[JsonMappingException]
      parseDefinitionModel("""{"type": "equality", "value": "∅", "justification": "id"}""") must throwA[JsonMappingException]
    }
  }

  "creating a term by equality" should {
    "use the given value" in {
      val books = new TermBooks()
      books.createTermDefinitionByEquality("singleton a", "a") must beSuccessfulResponse
      books.getTermDefinition("New").definition must beEqualTo(TermDefinitionEntry.Equality(Singleton(a), Equals))
      books.getTermDefinition("New").serializedLines must contain("  (= $0 singleton t0)")
    }
    "reject a value that mentions the term" in {
      new TermBooks().createTermDefinitionByEquality("singleton _") must beBadRequestWithMessage("_")
    }
    "reject a missing value" in {
      new TermBooks().createTermDefinitionByEquality("") must beBadRequestWithMessage("Value must be given")
    }
  }

  "creating a term by a property" should {
    "use the given justification" in {
      val books = new TermBooks(exists)
      books.createTermDefinitionByProperty("∈ _ ℕ", exists.id) must beSuccessfulResponse
      books.getTermDefinition("New").definition must beEqualTo(TermDefinitionEntry.Property(predicate, Some(TermJustification(exists.summary))))
    }
    "find the extraction that matches" in {
      val books = new TermBooks(existsAndMore)
      books.createTermDefinitionByProperty("∈ _ ℕ", existsAndMore.id) must beSuccessfulResponse
      books.getTermDefinition("New").justification.flatMap(_.extraction).map(_.result.conclusion) must beSome(exists.conclusion: Statement)
    }
    "allow an incomplete justification" in {
      val books = new TermBooks(incompleteExists)
      books.createTermDefinitionByProperty("∈ _ ℕ", exists.id) must beSuccessfulResponse
      books.isInferenceComplete(books.getTermDefinition("New").definitionInference) must beFalse
    }
    "reject a missing, unknown or invalid justification" in {
      val books = new TermBooks(exists)
      books.createTermDefinitionByProperty("∈ _ ℕ", "") must beBadRequestWithMessage("Justification must be given")
      books.createTermDefinitionByProperty("∈ _ ℕ", "unknown") must beBadRequestWithMessage("Could not find justification inference")
      books.createTermDefinitionByProperty("∈ _ ℤ", exists.id) must beBadRequestWithMessage("'Natural Exists' does not justify this definition")
    }
    "reject an equality" in {
      new TermBooks(exists).createTermDefinitionByProperty("= _ ∅", exists.id) must beBadRequestWithMessage("should be defined by equality instead")
    }
  }

  "editing a term's definition" should {
    "change the value of one defined by equality" in {
      val books = new TermBooks(equalTerm)
      books.editTermValue("Z", "ℕ") must beSuccessfulResponse
      books.getTermDefinition("Z").definition must beEqualTo(TermDefinitionEntry.Equality(Naturals, Equals))
    }
    "change the property and justification together" in {
      val otherExists = createInference("Integer Exists", Nil, Exists("n")(ElementOf($, Integers)))
      val books = new TermBooks(exists, otherExists, justifiedTerm)
      books.editTermProperty("N", "∈ _ ℤ", exists.id) must beBadRequestWithMessage("does not justify")
      books.editTermProperty("N", "∈ _ ℤ", otherExists.id) must beSuccessfulResponse
      books.getTermDefinition("N").justificationInferenceId must beSome(otherExists.id)
    }
    "allow only the justification of a cited term to change" in {
      val books = new TermBooks(exists, existsAlternative, justifiedTerm, usesTerm)
      books.editTermProperty("N", "∈ _ ℕ", existsAlternative.id) must beSuccessfulResponse
      books.getTermDefinition("N").justificationInferenceId must beSome(existsAlternative.id)
    }
    "reject changing the property of a cited term" in {
      val otherExists = createInference("Integer Exists", Nil, Exists("n")(ElementOf($, Integers)))
      new TermBooks(exists, otherExists, justifiedTerm, usesTerm).editTermProperty("N", "∈ _ ℤ", otherExists.id) must beBadRequestWithMessage("already depended on by Uses N")
    }
    "reject a justification that comes after the term" in {
      new TermBooks(exists, justifiedTerm, existsAlternative).editTermProperty("N", "∈ _ ℕ", existsAlternative.id) must beBadRequestWithMessage("Could not find justification inference")
    }
    "reject changing the kind of definition" in {
      val books = new TermBooks(exists, justifiedTerm, equalTerm)
      books.editTermValue("N", "ℕ") must beBadRequestWithMessage("not a term defined by equality")
      books.editTermProperty("Z", "∈ _ ℕ", exists.id) must beBadRequestWithMessage("not a term defined by a property")
    }
  }

  "a term's justification" should {
    "be a usage of the inferences it depends on" in {
      given availableEntries: AvailableEntries = createAvailableEntries(orderedEntries :+ existsAndMore)
      val extractedTerm = createTermWithJustification(TermJustification.find(existsAndMore.id, Nil, predicate).get)
      val books = new TermBooks(existsAndMore, extractedTerm)
      def getEntryUsages(entry: ChapterEntry) = books.entryController.getInferenceUsages(entry).flatMap(_.entryUsages)
      getEntryUsages(existsAndMore).map(u => (u.link.title, u.inferenceIds)) must beEqualTo(Seq(("N", Set(existsAndMore.id))))
      getEntryUsages(extractRightConjunct).map(_.link.title) must contain("N")
    }
    "prevent the justifying inference from being deleted or moved" in {
      val books = new TermBooks(exists, justifiedTerm)
      books.deleteEntry("Natural Exists") must beBadRequestWithMessage("""Entry "N" depends on "Natural Exists"""")
      books.chapterController.moveEntryToIndex(books.bookKey, books.chapterKey, books.getEntryKey("Natural Exists"), books.globalContext.allEntries.length - 1) must beBadRequestWithMessage("""Entry "N" depends on "Natural Exists"""")
    }
    "prevent the justifying theorem from being restated" in {
      val books = new TermBooks(incompleteExists, justifiedTerm)
      books.theoremController.updatePremises(books.bookKey, books.chapterKey, books.getEntryKey("Natural Exists"), Seq("∈ ∅ ℕ")) must beBadRequestWithMessage("""Entry "N" depends on "Natural Exists"""")
    }
    "prevent the existence attribute from being removed" in {
      val books = new TermBooks(exists, justifiedTerm)
      Try(books.entryController.editAttributes(books.bookKey, books.chapterKey, books.getEntryKey("∃"), Nil)).fold(_.getMessage, _.getBody.toString) must contain("""the definition of "N" would be invalid""")
    }
    "be updated when the justifying inference is renamed" in {
      val books = new TermBooks(exists, justifiedTerm)
      books.entryController.editName(books.bookKey, books.chapterKey, books.getEntryKey("Natural Exists"), "Renamed") must beSuccessfulResponse
      books.getTermDefinition("N").justification.map(_.inference.name) must beSome("Renamed")
    }
    "be updated when a symbol it uses is renamed" in {
      given availableEntries: AvailableEntries = createAvailableEntries(orderedEntries :+ existsAndMore)
      val extractedTerm = createTermWithJustification(TermJustification.find(existsAndMore.id, Nil, predicate).get)
      val books = new TermBooks(existsAndMore, extractedTerm)
      books.entryController.editSymbol(books.bookKey, books.chapterKey, books.getEntryKey("ℕ"), "NN") must beSuccessfulResponse
      val newTerm = books.getTermDefinition("N")
      val newInference = books.getEntry("Natural Exists and More").entry.asInstanceOf[Axiom]
      newInference.id must not(beEqualTo(existsAndMore.id))
      newTerm.justificationInferenceId must beSome(newInference.id)
      newTerm.definition.validate(Nil)(using books.getEntry("N").availableEntries) must beSuccessfulTry
    }
    "decide whether the term's definition is complete" in {
      val books = new TermBooks(exists, justifiedTerm)
      books.isInferenceComplete(justifiedTerm.definitionInference) must beTrue
      val incompleteBooks = new TermBooks(incompleteExists, justifiedTerm, equalTerm, usesTerm)
      incompleteBooks.isInferenceComplete(justifiedTerm.definitionInference) must beFalse
      incompleteBooks.isInferenceComplete(usesTerm) must beFalse
      incompleteBooks.isInferenceComplete(equalTerm.definitionInference) must beTrue
    }
    "decide whether the term's qualified definitions are complete" in {
      val function = TermVariablePlaceholder("f", 0)
      val argument = TermVariablePlaceholder("a", 1)
      val premises = Seq(Function(function), ElementOf(argument, Domain(function)))
      val applyPredicate = ElementOf(Pair(argument, $), function)
      val justification = createInference("Application Exists", premises, Exists("b")(applyPredicate))
      val unproved = createTheoremWithUnprovedConclusion(justification)
      given availableEntries: AvailableEntries = defaultAvailableEntries
      val applyTerm = simpleTermDefinition("applyNew", Seq(function, argument).map(placeholderToTermComponent), Format.default(2), premises, applyPredicate)
        .copy(determiningQualifiers = TermDefinitionEntry.getDeterminingQualifiers(premises))
        .withDefinition(TermDefinitionEntry.Property(applyPredicate, Some(TermJustification(justification.summary))))
      val Seq((_, qualifiedInference)) = applyTerm.qualifiedDefinitionInferences
      def isQualifiedDefinitionCompleteWithEntries(entries: ChapterEntry*) = context(defaultEntries ++ entries).definitions.isInferenceComplete(qualifiedInference)
      isQualifiedDefinitionCompleteWithEntries(justification, applyTerm) must beTrue
      isQualifiedDefinitionCompleteWithEntries(unproved, applyTerm) must beFalse
    }
  }

  "a term's uniqueness" should {
    val existsUniquely = existsAlternative
    val uniqueTerm = createTermWithJustification(TermJustification(existsUniquely.summary))
      .refreshDerivedContext(createAvailableEntries(orderedEntries :+ existsUniquely))
    val uniqueness = uniqueTerm.uniquenessInference.get
    val usesUniqueness = Theorem("Uses Uniqueness", uniqueness.variableDefinitions, uniqueness.premises, Conjunction(uniqueness.conclusion, uniqueness.conclusion), Seq(Theorem.Proof(Seq(
      Step.AssertionStep(uniqueness.conclusion, uniqueness.summary, Nil, Substitutions(Nil, Seq(a)))))))

    "be available once a term is created" in {
      val books = new TermBooks(existsUniquely)
      books.createTermDefinitionByProperty("∈ _ ℕ", existsUniquely.id) must beSuccessfulResponse
      books.getTermDefinition("New").uniquenessInference.map(_.name) must beSome("Uniqueness of New")
      books.getTermDefinition("New").uniquenessInference.map(books.isInferenceComplete) must beSome(true)
    }
    "be added or removed when the justification changes" in {
      val books = new TermBooks(exists, existsUniquely, uniqueTerm)
      books.editTermProperty("N", "∈ _ ℕ", exists.id) must beSuccessfulResponse
      books.getTermDefinition("N").uniquenessInference must beNone
      books.editTermProperty("N", "∈ _ ℕ", existsUniquely.id) must beSuccessfulResponse
      books.getTermDefinition("N").uniquenessInference must beSome(uniqueness)
    }
    "prevent a justification it depends on from being replaced while it's cited" in {
      val books = new TermBooks(exists, existsUniquely, uniqueTerm, usesUniqueness)
      Try(books.editTermProperty("N", "∈ _ ℕ", exists.id)).fold(_.getMessage, _.getBody.toString) must contain("""the proof of "Uses Uniqueness" uses "Uniqueness of N"""")
      books.getTermDefinition("N").uniquenessInference must beSome(uniqueness)
    }
    "prevent the term from being deleted while it's cited" in {
      new TermBooks(existsUniquely, uniqueTerm, usesUniqueness).deleteEntry("N") must beBadRequestWithMessage("""Entry "Uses Uniqueness" depends on "N"""")
    }
    "be updated, along with its citations, when a symbol it uses is renamed" in {
      val books = new TermBooks(existsUniquely, uniqueTerm, usesUniqueness)
      books.entryController.editSymbol(books.bookKey, books.chapterKey, books.getEntryKey("ℕ"), "NN") must beSuccessfulResponse
      val newUniqueness = books.getTermDefinition("N").uniquenessInference.get
      newUniqueness.id must not(beEqualTo(uniqueness.id))
      GetReferencedInferences(books.getEntry("Uses Uniqueness")).map(_.id) must contain(newUniqueness.id)
    }
    "be listed in the usages of the term" in {
      val books = new TermBooks(existsUniquely, uniqueTerm, usesUniqueness)
      books.entryController.getInferenceUsages(books.getTermDefinition("N")).flatMap(_.entryUsages).map(u => (u.link.title, u.inferenceIds)) must beEqualTo(Seq(("Uses Uniqueness", Set(uniqueness.id))))
    }
    "be complete only if the justification is" in {
      val incompleteExistsUniquely = createTheoremWithUnprovedConclusion(existsUniquely)
      new TermBooks(existsUniquely, uniqueTerm).isInferenceComplete(uniqueness) must beTrue
      val incompleteBooks = new TermBooks(incompleteExistsUniquely, uniqueTerm, usesUniqueness)
      incompleteBooks.isInferenceComplete(uniqueness) must beFalse
      incompleteBooks.isInferenceComplete(usesUniqueness) must beFalse
    }
    "not be duplicated by a new theorem" in {
      val books = new TermBooks(existsUniquely, uniqueTerm)
      val model = NewTheoremModel("Duplicate", "termVariables(a 0)", Seq("∈ a ℕ"), "= a N")
      books.chapterController.createTheorem(books.bookKey, books.chapterKey, model) must beBadRequestWithMessage("An inference with these premises and conclusion already exists")
    }
    "not be duplicated by editing a theorem" in {
      val similarTheorem = createTheoremWithUnprovedConclusion(createInference("Similar", Seq(ElementOf(a, Integers)), uniqueness.conclusion))
      val books = new TermBooks(existsUniquely, uniqueTerm, similarTheorem)
      books.theoremController.updatePremises(books.bookKey, books.chapterKey, books.getEntryKey("Similar"), uniqueness.premises.map(_.serialized)) must
        beBadRequestWithMessage("""Cannot have "Similar", as it's the same as "Uniqueness of N"""")
    }
  }
}
