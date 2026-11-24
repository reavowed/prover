package net.prover.proving.extraction

import net.prover.StepBuilderHelper
import net.prover.model.TestDefinitions.*
import net.prover.model.expressions.{Statement, TermVariable}
import net.prover.model.entries.{DeterminingQualifier, ParentTypeConditions, PropertyDefinitionOnType}
import net.prover.model.proof.StepContext
import net.prover.model.{AvailableEntries, Substitutions, TermVariablePlaceholder, VariableDefinitions}
import org.specs2.mutable.Specification

class QualifiedDefinitionDeconstructionSpec extends Specification with StepBuilderHelper {

  given availableEntries: AvailableEntries = defaultAvailableEntries

  private val f = TermVariablePlaceholder("f", 0)
  private val A = TermVariablePlaceholder("A", 1)
  private val x = TermVariablePlaceholder("x", 2)
  private val y = TermVariablePlaceholder("y", 3)
  given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(f -> 0, A -> 0, x -> 0, y -> 0))

  // The variables introduced by specifying the two quantifiers in the definition
  private val newA = TermVariable(4, Nil)
  private val newB = TermVariable(5, Nil)

  private def qualifiedExtractions(premise: Statement)(using StepContext): Seq[PremiseExtraction] = {
    val qualifiedInference = Commutative.qualifiedVersions.head.deconstruction.inference
    ExtractionCalculator.getPremiseExtractions(premise)
      .filter(_.extractionDefinition.extractionInferences.headOption.contains(qualifiedInference))
  }

  /** Applies the qualified extraction of `x ∘ y = y ∘ x` from "∘ is commutative", returning the conclusion, whether a
    * step was produced, and any remaining targets. */
  private def applyCommutativity(using stepContext: StepContext): (Statement, Boolean, Seq[Statement]) = {
    val extraction = qualifiedExtractions(Commutative(f))
      .find(_.conclusion == Equals(Apply(f, Pair(newA, newB)), Apply(f, Pair(newB, newA))))
      .get
    val premise = stepContext.premises.find(_.statement == Commutative(f).asInstanceOf[Statement]).get
    val (conclusion, step, targets) = ExtractionApplier.getPremiseExtractionStepWithPremises(
      premise,
      extraction,
      Substitutions(Nil, Seq(f, A, x, y, x, y)),
      None,
      None
    ).get
    (conclusion, step.nonEmpty, targets.map(_.statement))
  }

  "a property mentioning a term fixed by a qualifier" should {
    "be restated in terms of the qualifier's variable" in {
      Commutative.qualifiedVersions.map(v => (v.qualifier, v.definingStatement)) must beEqualTo(Seq(
        (BinaryOperationOn, ForAllIn("a", A)(ForAllIn("b", A)(Equals(Apply(f, Pair($.^, $)), Apply(f, Pair($, $.^))))))))
    }

    "not be restated if it doesn't mention the fixed term" in {
      val definition = PropertyDefinitionOnType(
        "idempotentAtSelf",
        ParentTypeConditions(BinaryOperation, None, None, None, ConjunctionDefinition),
        None,
        Equals(Apply(f, Pair(f, f)), f))(Seq(DeterminingQualifier(BinaryOperationOn, Equals)))
      definition.qualifiedVersions must beEmpty
    }

    "be restated using a qualifier that leaves other variables undetermined" in {
      // `from A to B` fixes A as domain(f), but leaves B free - it only appears in the qualifier premise
      val B = TermVariablePlaceholder("B", 2)
      val injective = PropertyDefinitionOnType(
        "injective",
        ParentTypeConditions(Function, None, None, None, ConjunctionDefinition),
        None,
        ForAllIn("x", Domain(f))(ForAllIn("y", Domain(f))(Implication(Equals(Apply(f, $.^), Apply(f, $)), Equals($.^, $)))))(Seq(DeterminingQualifier(FunctionFrom, Equals)))
      val qualifiedDefinition = ForAllIn("x", A)(ForAllIn("y", A)(Implication(Equals(Apply(f, $.^), Apply(f, $)), Equals($.^, $))))
      val Seq(version) = injective.qualifiedVersions

      version.deconstruction.inference.name must beEqualTo("Definition of Injective from A to B")
      version.deconstruction.inference.premises must beEqualTo(Seq(injective.statementDefinition(f), Conjunction(Function(f), FunctionFrom(f, A, B))))
      version.deconstruction.inference.conclusion must beEqualTo(qualifiedDefinition)
      version.constructionInference.premises must beEqualTo(Seq(Conjunction(Function(f), FunctionFrom(f, A, B)), qualifiedDefinition))
    }

    "not change the bare definition's inferences" in {
      Commutative.statementDefinition.deconstructionInference.get.conclusion must beEqualTo(
        Conjunction(BinaryOperation(f), ForAllIn("a", BaseSet(f))(ForAllIn("b", BaseSet(f))(Equals(Apply(f, Pair($.^, $)), Apply(f, Pair($, $.^)))))))
    }

    "name the qualified deconstruction after the qualifier" in {
      Commutative.qualifiedVersions.head.deconstruction.inference.name must beEqualTo("Definition of Commutative on A")
    }

    "have a qualified construction" in {
      val construction = Commutative.qualifiedVersions.head.constructionInference
      construction.name must beEqualTo("Definition of Commutative on A")
      construction.premises must beEqualTo(Seq(
        Conjunction(BinaryOperation(f), BinaryOperationOn(f, A)),
        ForAllIn("a", A)(ForAllIn("b", A)(Equals(Apply(f, Pair($.^, $)), Apply(f, Pair($, $.^)))))))
      construction.conclusion must beEqualTo(Commutative(f))
    }

    "not deconstruct the conclusion of the qualified construction again" in {
      val construction = Commutative.qualifiedVersions.head.constructionInference
      ExtractionCalculator.getInferenceExtractions(construction).map(_.extractionDefinition.extractionInferences) must beEqualTo(Seq(Nil))
    }

    "have a qualified deconstruction taking the usual form of the qualifier" in {
      Commutative.qualifiedVersions.head.deconstruction.inference.premises must beEqualTo(Seq(
        Commutative(f),
        Conjunction(BinaryOperation(f), BinaryOperationOn(f, A))))
    }

    "find an extraction from the property with premises stated in terms of the qualifier" in {
      given stepContext: StepContext = createBaseStepContext(Seq(Conjunction(BinaryOperation(f), BinaryOperationOn(f, A)), Commutative(f)))

      qualifiedExtractions(Commutative(f)).map(e => (e.conclusion, e.premises)) must contain(
        (Equals(Apply(f, Pair(newA, newB)), Apply(f, Pair(newB, newA))), Seq(Conjunction(BinaryOperation(f), BinaryOperationOn(f, A)), ElementOf(newA, A), ElementOf(newB, A))))
    }

    "find the qualifier inside a compound premise" in {
      given stepContext: StepContext = createBaseStepContext(Seq(Conjunction(Conjunction(BinaryOperation(f), BinaryOperationOn(f, A)), Commutative(f))))

      // Both the conjunction and its "∘ is on A" conjunct are known, but they should only give one extraction
      qualifiedExtractions(Commutative(f)).map(e => (e.conclusion, e.premises)).count(_ == (
        Equals(Apply(f, Pair(newA, newB)), Apply(f, Pair(newB, newA))),
        Seq(Conjunction(BinaryOperation(f), BinaryOperationOn(f, A)), ElementOf(newA, A), ElementOf(newB, A)))) must beEqualTo(1)
    }

    "find the qualifier when its parts are known separately" in {
      given stepContext: StepContext = createBaseStepContext(Seq(BinaryOperation(f), BinaryOperationOn(f, A), Commutative(f)))

      qualifiedExtractions(Commutative(f)).map(_.premises) must contain(Seq(Conjunction(BinaryOperation(f), BinaryOperationOn(f, A)), ElementOf(newA, A), ElementOf(newB, A)))
    }

    "not offer a qualified extraction if the qualifier is not known" in {
      given stepContext: StepContext = createBaseStepContext(Seq(Commutative(f)))

      qualifiedExtractions(Commutative(f)) must beEmpty
    }

    "apply the extraction with every premise found directly" in {
      given stepContext: StepContext = createBaseStepContext(Seq(Conjunction(BinaryOperation(f), BinaryOperationOn(f, A)), Commutative(f), ElementOf(x, A), ElementOf(y, A)))
      applyCommutativity must beEqualTo((Equals(Apply(f, Pair(x, y)), Apply(f, Pair(y, x))), true, Nil))
    }

    "apply the extraction with the qualifier assembled from its parts" in {
      given stepContext: StepContext = createBaseStepContext(Seq(BinaryOperation(f), BinaryOperationOn(f, A), Commutative(f), ElementOf(x, A), ElementOf(y, A)))
      applyCommutativity must beEqualTo((Equals(Apply(f, Pair(x, y)), Apply(f, Pair(y, x))), true, Nil))
    }
  }

  "a qualifier fixing a term in its type's definition" should {
    val B = TermVariablePlaceholder("B", 2)
    val qualifiedFunctionDefinition = Conjunction(PairSet(f), ForAllIn("a", A)(ExistsUnique("b")(ElementOf(Pair($.^, $), f))))

    "restate the type's definition in terms of the qualifier's variables" in {
      val qualified = FunctionFrom.qualifiedTypeDefinition.get
      qualified.definingStatement must beEqualTo(qualifiedFunctionDefinition)
      qualified.deconstructionInference.name must beEqualTo("Definition of Function from A to B")
      qualified.deconstructionInference.premises must beEqualTo(Seq(Conjunction(Function(f), FunctionFrom(f, A, B))))
      qualified.deconstructionInference.conclusion must beEqualTo(qualifiedFunctionDefinition)
    }

    "need the qualifier's own definition to construct the type" in {
      val construction = FunctionFrom.qualifiedTypeDefinition.get.constructionInference
      construction.premises must beEqualTo(Seq(qualifiedFunctionDefinition, Conjunction(Equals(Domain(f), A), Subset(Range(f), B))))
      construction.conclusion must beEqualTo(Conjunction(Function(f), FunctionFrom(f, A, B)))
    }

    "restate a type whose definition mentions the fixed term several times" in {
      BinaryOperationOn.qualifiedTypeDefinition.get.definingStatement must beEqualTo(Conjunction(Function(f), FunctionFrom(f, Product(A, A), A)))
    }

    "keep the qualifier's definition as a premise of the construction when no theorem proves it" in {
      BinaryOperationOn.qualifiedTypeDefinition.get.constructionInference.premises must beEqualTo(Seq(
        Conjunction(Function(f), FunctionFrom(f, Product(A, A), A)),
        Equals(BaseSet(f), A)))
    }

    "drop the qualifier's definition from the construction's premises when a theorem proves it" in {
      val baseSetOfProductFunction = createInference("Base Set of Product Function", Seq(Conjunction(Function(f), FunctionFrom(f, Product(A, A), B))), Equals(BaseSet(f), A))
      val refreshed = BinaryOperationOn.refreshDerivedContext(defaultAvailableEntriesPlus(baseSetOfProductFunction))
      (refreshed.qualifierDefinitionTheorem.map(_.name) must beSome("Base Set of Product Function")) and
        (refreshed.qualifiedTypeDefinition.get.constructionInference.premises must beEqualTo(Seq(Conjunction(Function(f), FunctionFrom(f, Product(A, A), A))))) and
        (refreshed must beEqualTo(BinaryOperationOn))
    }

    "not extract from the qualified construction by deconstructing it again" in {
      val construction = FunctionFrom.qualifiedTypeDefinition.get.constructionInference
      val deconstructionIds = Set(
        FunctionFrom.qualifiedTypeDefinition.get.deconstructionInference.id,
        Function.statementDefinition.deconstructionInference.get.id,
        FunctionFrom.statementDefinition.deconstructionInference.get.id)
      ExtractionCalculator.getInferenceExtractions(construction)
        .flatMap(_.extractionDefinition.extractionInferences)
        .filter(i => deconstructionIds.contains(i.id)) must beEmpty
    }

    "extract the qualified definition from the usual form of the qualifier" in {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(f -> 0, A -> 0, B -> 0))
      given stepContext: StepContext = createBaseStepContext(Seq(Conjunction(Function(f), FunctionFrom(f, A, B))))
      val deconstruction = FunctionFrom.qualifiedTypeDefinition.get.deconstructionInference

      ExtractionCalculator.getPremiseExtractions(Conjunction(Function(f), FunctionFrom(f, A, B)))
        .filter(_.extractionDefinition.extractionInferences == Seq(deconstruction))
        .map(e => (e.conclusion, e.premises)) must beEqualTo(Seq((qualifiedFunctionDefinition, Nil)))
    }
  }

  "the entry page props" should {
    import com.fasterxml.jackson.databind.JsonNode
    import net.prover.JsonMapping
    def toJson(entry: AnyRef): JsonNode = JsonMapping.objectMapper.readTree(JsonMapping.toString(entry))

    "include the ids of a property's qualified inferences, but not the qualifiers they come from" in {
      val json = toJson(Commutative)
      val version = Commutative.qualifiedVersions.head
      json.get("qualifiedInferences").toString must beEqualTo(
        s"""[{"description":"on A","constructionInferenceId":"${version.constructionInference.id}","deconstructionInferenceId":"${version.deconstruction.inference.id}"}]""")
      json.has("determiningQualifiers") must beFalse
      json.has("qualifiedVersions") must beFalse
    }

    "include the ids of a qualifier's qualified type inferences, but not its equality definition" in {
      val json = toJson(FunctionFrom)
      val qualified = FunctionFrom.qualifiedTypeDefinition.get
      json.get("qualifiedInferences").toString must beEqualTo(
        s"""[{"description":"of Function from A to B","constructionInferenceId":"${qualified.constructionInference.id}","deconstructionInferenceId":"${qualified.deconstructionInference.id}"}]""")
      json.has("equalityDefinition") must beFalse
      json.has("qualifiedTypeDefinition") must beFalse
    }
  }

  "a term definition whose first premise is a type statement" should {
    import net.prover.model.entries.TermDefinitionEntry
    import net.prover.model.Format
    // Variables of the term definitions: the qualifier's A and B come after the term's own components
    val qualifiedA = TermVariable(2, Nil)
    val qualifiedB = TermVariable(3, Nil)

    def applyDefinition(function: TermVariablePlaceholder, argument: TermVariablePlaceholder, componentOrder: Seq[TermVariablePlaceholder]): TermDefinitionEntry = {
      val premises = Seq(Function(function), ElementOf(argument, Domain(function)))
      simpleTermDefinition("apply", componentOrder.map(placeholderToTermComponent), Format.default(2), premises, ElementOf(Pair(argument, $), function))
        .copy(determiningQualifiers = TermDefinitionEntry.getDeterminingQualifiers(premises))
    }

    "restate its premises in terms of the qualifier's variables" in {
      val function = TermVariablePlaceholder("f", 0)
      val argument = TermVariablePlaceholder("a", 1)
      val apply = applyDefinition(function, argument, Seq(function, argument))
      val Seq((qualifier, inference)) = apply.qualifiedDefinitionInferences

      qualifier must beEqualTo(FunctionFrom)
      inference.name must beEqualTo("Definition of Apply from A to B")
      inference.premises must beEqualTo(Seq(Conjunction(Function(function), FunctionFrom(function, qualifiedA, qualifiedB)), ElementOf(argument, qualifiedA)))
      inference.conclusion must beEqualTo(apply.definingStatement)
      inference.variableDefinitions.terms.map(_.name) must beEqualTo(Seq("f", "a", "A", "B"))
    }

    "restate the premises for a type statement about a component other than the first" in {
      val argument = TermVariablePlaceholder("a", 0)
      val function = TermVariablePlaceholder("f", 1)
      val Seq((_, inference)) = applyDefinition(function, argument, Seq(argument, function)).qualifiedDefinitionInferences

      inference.premises must beEqualTo(Seq(Conjunction(Function(function), FunctionFrom(function, qualifiedA, qualifiedB)), ElementOf(argument, qualifiedA)))
    }

    "qualify a type premise other than the first" in {
      // Shaped like function composition: f ∘ g, with premises that f and g are functions, defined in terms of domain(g)
      val first = TermVariablePlaceholder("f", 0)
      val second = TermVariablePlaceholder("g", 1)
      val premises = Seq(Function(first), Function(second))
      val composition = simpleTermDefinition("compose", Seq(first, second).map(placeholderToTermComponent), Format.default(2), premises, ElementOf($, Product(Domain(second), Domain(second))))
        .copy(determiningQualifiers = TermDefinitionEntry.getDeterminingQualifiers(premises))
      val Seq((_, inference)) = composition.qualifiedDefinitionInferences

      inference.name must beEqualTo("Definition of Compose from A to B")
      inference.premises must beEqualTo(Seq(Function(first), Conjunction(Function(second), FunctionFrom(second, qualifiedA, qualifiedB))))
      inference.conclusion must beEqualTo(ElementOf(composition.defaultValue, Product(qualifiedA, qualifiedA)))
    }

    "qualify each type premise separately when terms of several components appear" in {
      val first = TermVariablePlaceholder("f", 0)
      val second = TermVariablePlaceholder("g", 1)
      val premises = Seq(Function(first), Function(second))
      val definition = simpleTermDefinition("pairOfDomains", Seq(first, second).map(placeholderToTermComponent), Format.default(2), premises, ElementOf($, Product(Domain(first), Domain(second))))
        .copy(determiningQualifiers = TermDefinitionEntry.getDeterminingQualifiers(premises))

      definition.qualifiedDefinitionInferences.map(_._2.premises) must beEqualTo(Seq(
        Seq(Conjunction(Function(first), FunctionFrom(first, qualifiedA, qualifiedB)), Function(second)),
        Seq(Function(first), Conjunction(Function(second), FunctionFrom(second, qualifiedA, qualifiedB)))))
    }

    "not be restated if no premise is a type statement" in {
      val function = TermVariablePlaceholder("f", 0)
      val argument = TermVariablePlaceholder("a", 1)
      val premises = Seq(ElementOf(argument, Domain(function)))
      val definition = simpleTermDefinition("apply", Seq(function, argument).map(placeholderToTermComponent), Format.default(2), premises, ElementOf(Pair(argument, $), function))
        .copy(determiningQualifiers = TermDefinitionEntry.getDeterminingQualifiers(premises))
      definition.qualifiedDefinitionInferences must beEmpty
    }

    "include the qualified inference ids in the entry page props" in {
      import net.prover.JsonMapping
      val function = TermVariablePlaceholder("f", 0)
      val argument = TermVariablePlaceholder("a", 1)
      val apply = applyDefinition(function, argument, Seq(function, argument))
      val json = JsonMapping.objectMapper.readTree(JsonMapping.toString(apply))
      json.get("qualifiedInferences").toString must beEqualTo(s"""[{"description":"from A to B","inferenceId":"${apply.qualifiedDefinitionInferences.head._2.id}"}]""")
      json.has("determiningQualifiers") must beFalse
    }
  }
}
