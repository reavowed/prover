package net.prover.model

import net.prover.model.TestDefinitions.{*, given}
import net.prover.model.entries.{Axiom, ChapterEntry, TermDefinitionEntry, TermJustification}
import net.prover.model.expressions.{FunctionParameter, Statement}
import org.specs2.execute.Result
import org.specs2.mutable.Specification

class TermDefinitionSpec extends Specification {

  private def parseTermDefinition(serializedDefinition: String, entries: Seq[ChapterEntry]): TermDefinitionEntry = {
    given availableEntries: AvailableEntries = defaultAvailableEntriesPlus(entries*)
    ChapterEntry.parser.parseAndDiscard(serializedDefinition).asInstanceOf[TermDefinitionEntry]
  }
  private def testParsingAndSerialization(termDefinition: TermDefinitionEntry, entries: ChapterEntry*): Result = {
    val reparsedDefinition = parseTermDefinition(termDefinition.serializedLines.mkString("\n"), entries)
    reparsedDefinition must beEqualTo(termDefinition)
    // Terms are equal if their symbols are, so check what the term is defined to be as well
    reparsedDefinition.definition must beEqualTo(termDefinition.definition)
    reparsedDefinition.serializedLines must beEqualTo(termDefinition.serializedLines)
  }
  private def createConstantTermDefinition(symbol: String, definition: TermDefinitionEntry.Definition): TermDefinitionEntry = {
    TermDefinitionEntry(symbol, Nil, Nil, None, None, Format.default(Nil, Nil), Nil, definition, None, Nil, Nil)
  }
  private def createPropertyDefinitionWithJustification(predicate: Statement, justification: Axiom): TermDefinitionEntry.Definition = {
    TermDefinitionEntry.Property(predicate, Some(TermJustification(justification.summary)))
  }

  private val isEmpty = ForAll("x")(Negation(ElementOf(FunctionParameter(0, 0), FunctionParameter(0, 1))))
  private val emptySetExists = createInference("Empty Set Exists", Nil, Exists("a")(isEmpty))
  private val emptySetExistsUniquely = createInference("Empty Set Exists Uniquely", Nil, ExistsUnique("a")(isEmpty))
  private val emptySetExistsConditionally = createInference("Empty Set Exists Conditionally", Seq(ElementOf(a, b)), ExistsUnique("a")(isEmpty))
  private val emptySetExistsAndMore = createInference("Empty Set Exists and More", Nil, Conjunction(Equals(a, a), ExistsUnique("a")(isEmpty)))

  "term definition parser" should {
    "parse a term constant" in {
      testParsingAndSerialization(createConstantTermDefinition("∅", createPropertyDefinitionWithJustification(isEmpty, emptySetExistsUniquely)), emptySetExistsUniquely)
    }

    "parse a term justified by existence without uniqueness" in {
      testParsingAndSerialization(createConstantTermDefinition("∅", createPropertyDefinitionWithJustification(isEmpty, emptySetExists)), emptySetExists)
    }

    "parse a term with premises" in {
      val predicate = ForAll("x")(Equivalence(
        ElementOf(FunctionParameter(0, 0), FunctionParameter(0, 1)),
        ForAll("y")(Implication(
          ElementOf(FunctionParameter(0, 0), a),
          ElementOf(FunctionParameter(0, 1), FunctionParameter(0, 0))))))
      val premise = Negation(Equals(a, EmptySet))
      val intersectionExists = createInference("Intersection Exists", Seq(premise), ExistsUnique("b")(predicate))
      testParsingAndSerialization(
        TermDefinitionEntry(
          "intersection",
          Nil,
          Seq(a),
          None,
          None,
          Format.Explicit("%0%1", "⋂a", 2, requiresBrackets = false, requiresComponentBrackets = true),
          Seq(premise),
          createPropertyDefinitionWithJustification(predicate, intersectionExists),
          None,
          Nil,
          Nil),
        intersectionExists)
    }
    "parse a term with a disambiguator" in {
      testParsingAndSerialization(createConstantTermDefinition("0", TermDefinitionEntry.Equality(EmptySet, Equals)).copy(disambiguator = Some("ℕ")))
    }
    "parse a term with a disambiguator adder" in {
      testParsingAndSerialization(
        createConstantTermDefinition("⍳", TermDefinitionEntry.Equality(EmptySet, Equals)).copy(
          disambiguator = Some("ℤ"),
          disambiguatorAdders = Seq(DisambiguatorAdder(Apply.template($.template, a.template), "ℤ"))))
    }

    "parse a term equal to one with a bound variable" in {
      val value = Comprehension.bind("x")(Naturals, Negation(Equals($, EmptySet)))
      val term = createConstantTermDefinition("ℕ^+", TermDefinitionEntry.Equality(value, Equals))
      term.definitionPredicate must beEqualTo(Equals($, value))
      testParsingAndSerialization(term)
    }

    "parse a term defined by an equality that mentions the term itself as a property" in {
      val predicate = Equals($, Singleton($))
      val exists = createInference("Quine Atom Exists", Nil, Exists("a")(predicate))
      val term = createConstantTermDefinition("Q", createPropertyDefinitionWithJustification(predicate, exists))
      testParsingAndSerialization(term, exists)
      parseTermDefinition(term.serializedLines.mkString("\n"), Seq(exists)).value must beNone
    }

    "parse a term justified by an extraction" in {
      given availableEntries: AvailableEntries = defaultAvailableEntriesPlus(emptySetExistsAndMore)
      val justification = TermJustification.find(emptySetExistsAndMore.id, Nil, isEmpty).get
      justification.inference must beEqualTo(emptySetExistsAndMore.summary)
      justification.result.conclusion must beEqualTo(ExistsUnique("a")(isEmpty))
      justification.referencedInferences.map(_.id) must beEqualTo(Seq(emptySetExistsAndMore.id, extractRightConjunct.id))
      testParsingAndSerialization(createConstantTermDefinition("∅", TermDefinitionEntry.Property(isEmpty, Some(justification))), emptySetExistsAndMore)
    }

    "reject invalid justifications" in {
      val definition = s"term ∅ () (${isEmpty.serialized})"
      val entries = Seq(emptySetExistsUniquely, emptySetExistsConditionally, emptySetExistsAndMore)
      parseTermDefinition(s"$definition justification (${emptySetExistsUniquely.id})", entries).justificationInferenceId must beSome(emptySetExistsUniquely.id)
      parseTermDefinition(definition, entries) must throwAn[Exception]("no justification given")
      parseTermDefinition(s"$definition justification (unknown)", entries) must throwAn[Exception]("Could not find justification inference with id unknown")
      parseTermDefinition(s"$definition justification (${emptySetExistsConditionally.id})", entries) must throwAn[Exception]("does not justify this definition")
      parseTermDefinition(s"$definition justification (${emptySetExistsAndMore.id})", entries) must throwAn[Exception]("does not justify this definition")
      parseTermDefinition(s"$definition justification (${emptySetExistsAndMore.id} unknown)", entries) must throwAn[Exception]("Could not find extraction of 'Empty Set Exists and More' with id unknown")
      parseTermDefinition(s"$definition justification (${specification.id})", entries) must throwAn[Exception]("does not justify this definition")
      parseTermDefinition(s"$definition justification ()", entries) must throwAn[Exception]("a justification must be")
      parseTermDefinition(s"term 0 () (= $$0 ∅) justification (${emptySetExistsUniquely.id})", entries) must throwAn[Exception]("does not need a justification")
    }
  }

  "finding a term justification" should {
    "use the inference itself rather than an extraction if it's enough" in {
      given availableEntries: AvailableEntries = defaultAvailableEntriesPlus(emptySetExistsUniquely)
      TermJustification.find(emptySetExistsUniquely.id, Nil, isEmpty) must beSuccessfulTry(TermJustification(emptySetExistsUniquely.summary))
    }
    "allow a premise of the term, and others that the inference doesn't use" in {
      given availableEntries: AvailableEntries = defaultAvailableEntriesPlus(emptySetExistsConditionally)
      TermJustification.find(emptySetExistsConditionally.id, Seq(Equals(a, b), ElementOf(a, b)), isEmpty) must beSuccessfulTry
      TermJustification.find(emptySetExistsConditionally.id, Seq(ElementOf(b, a)), isEmpty) must beFailedTry
    }
  }
}
