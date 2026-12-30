package net.prover.proving.extraction

import net.prover.StepBuilderHelper
import net.prover.model.TestDefinitions.*
import net.prover.model.expressions.{Statement, Term, TermVariable}
import net.prover.model.entries.{DeterminingQualifier, Justification, ParentTypeConditions, PropertyDefinitionOnType, RelatedObjectDefinition, RequiredParentObject, RequiredParentObjects, TermDefinitionEntry}
import net.prover.model.utils.ExpressionUtils
import net.prover.model.proof.{Step, StepContext}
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

  private val commutativeOnA = ForAllIn("a", A)(ForAllIn("b", A)(Equals(Apply(f, Pair($.^, $)), Apply(f, Pair($, $.^)))))
  private val binaryOperationOnA = Conjunction(BinaryOperation(f), BinaryOperationOn(f, A))
  private val commutativeBinaryOperationOnA = Conjunction(binaryOperationOnA, Commutative(f))
  private val commutativityConclusion = Equals(Apply(f, Pair(newA, newB)), Apply(f, Pair(newB, newA)))

  // A second property of binary operations, for statements with several properties
  private val Idempotent = PropertyDefinitionOnType(
    "idempotent",
    ParentTypeConditions(BinaryOperation, None, None, None, ConjunctionDefinition),
    None,
    ForAllIn("a", BaseSet(f))(Equals(Apply(f, Pair($, $)), $)))(Seq(DeterminingQualifier(BinaryOperationOn, Equals)))
  private val entriesWithIdempotent = defaultAvailableEntriesPlus(Idempotent)
  // "∘ is an idempotent commutative binary operation on A"
  private val idempotentCommutativeBinaryOperationOnA = Conjunction(Conjunction(binaryOperationOnA, Idempotent(f)), Commutative(f))

  // A related object of binary operations, and a property that requires it, as for invertibility. In the object's
  // definition, the object itself is t0 and the operation is t1, so the qualifier's variable is t2.
  private val identityElement = TermVariablePlaceholder("e", 0)
  private val identityOperation = TermVariablePlaceholder("f", 1)
  private val identitySet = TermVariablePlaceholder("A", 2)
  private def identityCondition(element: Term, operation: Term, set: Term): Statement = {
    Conjunction(ElementOf(element, set), ForAllIn("a", set)(Conjunction(Equals(Apply(operation, Pair($, element)), $), Equals(Apply(operation, Pair(element, $)), $))))
  }
  private val Identity = RelatedObjectDefinition(
    "identity",
    "e",
    ParentTypeConditions(BinaryOperation, None, None, None, ConjunctionDefinition),
    None,
    identityCondition(identityElement, identityOperation, BaseSet(identityOperation)))(Seq(DeterminingQualifier(BinaryOperationOn, Equals)))
  // e.g. `∀ a ∈ A ∃ b (b ∈ A ∧ a ∘ b = e ∧ b ∘ a = e)`, where e is the identity
  private def invertibilityCondition(set: Term, identity: Term): Statement = {
    ForAllIn("a", set)(Exists("b")(Conjunction(ElementOf($, set), Conjunction(Equals(Apply(f, Pair($.^, $)), identity), Equals(Apply(f, Pair($, $.^)), identity)))))
  }
  private val IdentitiesAreUnique = createInference("Identities Are Unique", Seq(BinaryOperation(f), Identity(A, f), Identity(x, f)), Equals(A, x))
  private val Invertible = PropertyDefinitionOnType(
    "invertible",
    ParentTypeConditions(BinaryOperation, None, Some(RequiredParentObjects(Seq(RequiredParentObject(Identity, Justification(IdentitiesAreUnique.summary))))), None, ConjunctionDefinition),
    None,
    // The identity is a parameter of the definition, bound outside the two quantifiers
    invertibilityCondition(BaseSet(f), $.^^))(Seq(DeterminingQualifier(BinaryOperationOn, Equals)))
  private val entriesWithIdentity = defaultAvailableEntriesPlus(Identity, IdentitiesAreUnique, Invertible)
  // "∘ is an invertible binary operation on A with identity x"
  private val invertibleBinaryOperationOnAWithIdentityX = Conjunction(Conjunction(binaryOperationOnA, Invertible(f)), Identity(x, f))

  private def qualifiedExtractions(premise: Statement, property: PropertyDefinitionOnType = Commutative)(using StepContext, AvailableEntries): Seq[PremiseExtraction] = {
    extractionsStartingWith(premise, property.qualifiedVersions.head.deconstructionInference)
  }
  private def extractionsStartingWith(premise: Statement, inference: net.prover.model.Inference)(using StepContext, AvailableEntries): Seq[PremiseExtraction] = {
    ExtractionCalculator.getPremiseExtractions(premise)
      .filter(_.extractionDefinition.extractionInferences.headOption.contains(inference))
  }
  private def rearrangements(extraction: PremiseExtraction): Seq[Statement] = {
    extraction.extractionDetails.extractionSteps.collect { case rearrangement: ConjunctionRearrangement => rearrangement.statement }
  }

  /** Applies the qualified extraction of `x ∘ y = y ∘ x` from the given premise, returning the conclusion, the step
    * produced, and any remaining targets. */
  private def applyCommutativity(premiseStatement: Statement)(using stepContext: StepContext, availableEntries: AvailableEntries): (Statement, Option[Step], Seq[Statement]) = {
    val extraction = qualifiedExtractions(premiseStatement).find(_.conclusion == commutativityConclusion).get
    val premise = stepContext.premises.find(_.statement == premiseStatement).get
    val (conclusion, step, targets) = ExtractionApplier.getPremiseExtractionStepWithPremises(
      premise,
      extraction,
      Substitutions(Nil, Seq(f, A, x, y, x, y)),
      None,
      None
    ).get
    (conclusion, step, targets.map(_.statement))
  }

  "a property mentioning a term fixed by a qualifier" should {
    "be restated in terms of the qualifier's variable" in {
      Commutative.qualifiedVersions.map(v => (v.qualifier, v.definingStatement)) must beEqualTo(Seq((BinaryOperationOn, commutativeOnA)))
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

      version.deconstructionInference.name must beEqualTo("Definition of Injective from A to B")
      // "f is an injective function from A to B"
      version.deconstructionInference.premises must beEqualTo(Seq(Conjunction(Conjunction(Function(f), FunctionFrom(f, A, B)), injective.statementDefinition(f))))
      version.deconstructionInference.conclusion must beEqualTo(qualifiedDefinition)
      version.constructionInference.premises must beEqualTo(Seq(Conjunction(Function(f), FunctionFrom(f, A, B)), qualifiedDefinition))
    }

    "not change the bare definition's inferences" in {
      Commutative.statementDefinition.deconstructionInference.get.conclusion must beEqualTo(
        Conjunction(BinaryOperation(f), ForAllIn("a", BaseSet(f))(ForAllIn("b", BaseSet(f))(Equals(Apply(f, Pair($.^, $)), Apply(f, Pair($, $.^)))))))
    }

    "name the qualified deconstruction after the qualifier" in {
      Commutative.qualifiedVersions.head.deconstructionInference.name must beEqualTo("Definition of Commutative on A")
    }

    "have a qualified construction" in {
      val construction = Commutative.qualifiedVersions.head.constructionInference
      construction.name must beEqualTo("Definition of Commutative on A")
      construction.premises must beEqualTo(Seq(binaryOperationOnA, commutativeOnA))
      construction.conclusion must beEqualTo(Commutative(f))
    }

    "not deconstruct the conclusion of the qualified construction again" in {
      val construction = Commutative.qualifiedVersions.head.constructionInference
      ExtractionCalculator.getInferenceExtractions(construction).map(_.extractionDefinition.extractionInferences) must beEqualTo(Seq(Nil))
    }

    "have a qualified deconstruction taking the property together with the usual form of the qualifier" in {
      Commutative.qualifiedVersions.head.deconstructionInference.premises must beEqualTo(Seq(commutativeBinaryOperationOnA))
    }

    "find an extraction with premises stated in terms of the qualifier" in {
      given stepContext: StepContext = createBaseStepContext(Seq(commutativeBinaryOperationOnA))

      qualifiedExtractions(commutativeBinaryOperationOnA).filter(_.conclusion == commutativityConclusion).map(e => (e.premises, rearrangements(e))) must beEqualTo(Seq(
        (Seq(ElementOf(newA, A), ElementOf(newB, A)), Nil)))
    }

    "offer a qualified extraction from the property on its own, taking the qualifier statement as a premise" in {
      given stepContext: StepContext = createBaseStepContext(Seq(Commutative(f)))
      // A new variable for the qualifier's A, named A_1 as A is taken, followed by the variables from specification
      val newSet = TermVariable(4, Nil)
      val (first, second) = (TermVariable(5, Nil), TermVariable(6, Nil))
      val operationOnNewSet = Conjunction(BinaryOperation(f), BinaryOperationOn(f, newSet))

      qualifiedExtractions(Commutative(f))
        .filter(_.conclusion == Equals(Apply(f, Pair(first, second)), Apply(f, Pair(second, first))))
        .map(e => (e.premises, rearrangements(e), e.variableDefinitions.terms.drop(4).map(_.name))) must beEqualTo(Seq(
          (Seq(operationOnNewSet, ElementOf(first, newSet), ElementOf(second, newSet)), Seq(Conjunction(operationOnNewSet, Commutative(f))), Seq("A_1", "a", "b"))))
    }

    "apply the extraction from the property on its own" in {
      val premises = Seq(Commutative(f), binaryOperationOnA, ElementOf(x, A), ElementOf(y, A))
      given stepContext: StepContext = createBaseStepContext(premises)
      val (first, second) = (TermVariable(5, Nil), TermVariable(6, Nil))
      val extraction = qualifiedExtractions(Commutative(f)).find(_.conclusion == Equals(Apply(f, Pair(first, second)), Apply(f, Pair(second, first)))).get
      val (conclusion, step, targets) = ExtractionApplier.getPremiseExtractionStepWithPremises(
        stepContext.premises.head,
        extraction,
        Substitutions(Nil, Seq(f, A, x, y, A, x, y)),
        None,
        None
      ).get

      (conclusion must beEqualTo(Equals(Apply(f, Pair(x, y)), Apply(f, Pair(y, x))))) and
        (targets.map(_.statement) must beEmpty) and
        (step.get must beStepThatMakesValidAndCompleteTheorem(premises, conclusion))
    }

    "offer a qualified extraction from a theorem's conclusion, taking the qualifier statement as a premise" in {
      val theorem = createInference("Commutativity", Nil, Commutative(f))
      // The theorem's only variable is f, so the qualifier's A is t1, followed by the variables from specification
      val (newSet, first, second) = (TermVariable(1, Nil), TermVariable(2, Nil), TermVariable(3, Nil))
      val qualifiedInference = Commutative.qualifiedVersions.head.deconstructionInference

      ExtractionCalculator.getInferenceExtractions(theorem)
        .filter(_.extractionDefinition.extractionInferences.headOption.contains(qualifiedInference))
        .filter(_.conclusion == Equals(Apply(f, Pair(first, second)), Apply(f, Pair(second, first))))
        .map(_.premises) must beEqualTo(Seq(
          Seq(Conjunction(BinaryOperation(f), BinaryOperationOn(f, newSet)), ElementOf(first, newSet), ElementOf(second, newSet))))
    }

    "mark the bare one of two extractions from a theorem that look the same" in {
      val theorem = createInference("Commutativity", Nil, Commutative(f))
      val qualifiedInference = Commutative.qualifiedVersions.head.deconstructionInference
      // `a ∘ b = b ∘ a`, where a and b are t1 and t2 via the bare definition, and t2 and t3 via the qualified one
      def isCommutativityConclusion(extraction: InferenceExtraction): Boolean = {
        extraction.conclusion == Equals(Apply(f, Pair(TermVariable(1, Nil), TermVariable(2, Nil))), Apply(f, Pair(TermVariable(2, Nil), TermVariable(1, Nil)))) ||
          extraction.conclusion == Equals(Apply(f, Pair(TermVariable(2, Nil), TermVariable(3, Nil))), Apply(f, Pair(TermVariable(3, Nil), TermVariable(2, Nil))))
      }
      val marked = Extraction.markBareDuplicates(ExtractionCalculator.getInferenceExtractions(theorem).filter(isCommutativityConclusion))

      marked.map { case (e, isBareDuplicate) => (e.extractionDefinition.extractionInferences.head.name, isBareDuplicate) } must contain(exactly(
        qualifiedInference.name -> false,
        Commutative.deconstructionInference.name -> true))
    }

    "apply the extraction" in {
      given stepContext: StepContext = createBaseStepContext(Seq(commutativeBinaryOperationOnA, ElementOf(x, A), ElementOf(y, A)))
      val (conclusion, step, targets) = applyCommutativity(commutativeBinaryOperationOnA)
      ((conclusion, targets) must beEqualTo((Equals(Apply(f, Pair(x, y)), Apply(f, Pair(y, x))), Nil))) and
        (step.get must beStepThatMakesValidAndCompleteTheorem(Seq(commutativeBinaryOperationOnA, ElementOf(x, A), ElementOf(y, A)), conclusion))
    }
  }

  "a statement with several properties" should {
    "extract its base and each property, but not the parts in between" in {
      given AvailableEntries = entriesWithIdempotent
      given stepContext: StepContext = createBaseStepContext(Seq(idempotentCommutativeBinaryOperationOnA))
      val conclusions = ExtractionCalculator.getPremiseExtractions(idempotentCommutativeBinaryOperationOnA).map(_.conclusion)

      (conclusions must contain(allOf[Statement](binaryOperationOnA, Idempotent(f), Commutative(f), BinaryOperation(f), BinaryOperationOn(f, A)))) and
        (conclusions must not(contain[Statement](Conjunction(binaryOperationOnA, Idempotent(f)))))
    }

    "apply a property's qualified deconstruction to a property next to the qualifier without rearranging" in {
      given AvailableEntries = entriesWithIdempotent
      given stepContext: StepContext = createBaseStepContext(Seq(idempotentCommutativeBinaryOperationOnA))

      qualifiedExtractions(idempotentCommutativeBinaryOperationOnA, Idempotent).filter(_.conclusion == Equals(Apply(f, Pair(newA, newA)), newA)).map(e => (e.premises, rearrangements(e))) must beEqualTo(Seq(
        (Seq(ElementOf(newA, A)), Nil)))
    }

    "apply a property's qualified deconstruction to a later property by rearranging the statement" in {
      given AvailableEntries = entriesWithIdempotent
      given stepContext: StepContext = createBaseStepContext(Seq(idempotentCommutativeBinaryOperationOnA))

      qualifiedExtractions(idempotentCommutativeBinaryOperationOnA).filter(_.conclusion == commutativityConclusion).map(e => (e.premises, rearrangements(e))) must beEqualTo(Seq(
        (Seq(ElementOf(newA, A), ElementOf(newB, A)), Seq(commutativeBinaryOperationOnA))))
    }

    "apply the extraction with a rearrangement" in {
      given AvailableEntries = entriesWithIdempotent
      given stepContext: StepContext = createBaseStepContext(Seq(idempotentCommutativeBinaryOperationOnA, ElementOf(x, A), ElementOf(y, A)))
      val (conclusion, step, targets) = applyCommutativity(idempotentCommutativeBinaryOperationOnA)

      (conclusion must beEqualTo(Equals(Apply(f, Pair(x, y)), Apply(f, Pair(y, x))))) and
        (targets must beEmpty) and
        (step.get.serializedLines.map(_.trim) must contain(startWith(ConjunctionRearrangement.label))) and
        (step.get must beStepThatMakesValidAndCompleteTheorem(Seq(idempotentCommutativeBinaryOperationOnA, ElementOf(x, A), ElementOf(y, A)), conclusion))
    }

    "apply the qualified type deconstruction to the base" in {
      given AvailableEntries = entriesWithIdempotent
      given stepContext: StepContext = createBaseStepContext(Seq(idempotentCommutativeBinaryOperationOnA))
      val deconstruction = BinaryOperationOn.qualifiedTypeDefinition.get.deconstructionInference

      ExtractionCalculator.getPremiseExtractions(idempotentCommutativeBinaryOperationOnA)
        .filter(_.extractionDefinition.extractionInferences.lastOption.contains(deconstruction))
        .map(e => (e.conclusion, e.premises)) must beEqualTo(Seq((Conjunction(Function(f), FunctionFrom(f, Product(A, A), A)), Nil)))
    }

    "find the conjunction introduction inference" in {
      summon[net.prover.model.ProvingContext].conjunctionIntroductionInferenceOption must beSome(combineConjunction: net.prover.model.Inference)
    }
  }

  "a related object mentioning a term fixed by a qualifier" should {
    "be restated in terms of the qualifier's variable" in {
      Identity.qualifiedVersions.map(v => (v.qualifier, v.definingStatement)) must beEqualTo(Seq(
        (BinaryOperationOn, identityCondition(identityElement, identityOperation, identitySet))))
    }

    "have qualified inferences taking the object together with the usual form of the qualifier" in {
      val version = Identity.qualifiedVersions.head
      val operationOnSet = Conjunction(BinaryOperation(identityOperation), BinaryOperationOn(identityOperation, identitySet))
      (version.deconstructionInference.name must beEqualTo("Definition of Identity on A")) and
        (version.deconstructionInference.premises must beEqualTo(Seq(Conjunction(operationOnSet, Identity(identityElement, identityOperation))))) and
        (version.constructionInference.premises must beEqualTo(Seq(operationOnSet, version.definingStatement))) and
        (version.constructionInference.conclusion must beEqualTo(Identity(identityElement, identityOperation))) and
        (Identity.inferences must contain(allOf[net.prover.model.Inference](version.constructionInference, version.deconstructionInference)))
    }

    "be recognised as part of a type statement" in {
      given AvailableEntries = entriesWithIdentity
      ExpressionUtils.getTypeStatement(invertibleBinaryOperationOnAWithIdentityX).map(_.propertiesAndObjects.map(_.baseStatement)) must beSome(Seq[Statement](Invertible(f), Identity(x, f)))
    }

    "apply its qualified deconstruction to an object after a property by rearranging the statement" in {
      given AvailableEntries = entriesWithIdentity
      given stepContext: StepContext = createBaseStepContext(Seq(invertibleBinaryOperationOnAWithIdentityX))

      extractionsStartingWith(invertibleBinaryOperationOnAWithIdentityX, Identity.qualifiedVersions.head.deconstructionInference)
        .filter(_.conclusion == identityCondition(x, f, A))
        .map(e => (e.premises, rearrangements(e))) must beEqualTo(Seq(
          (Nil, Seq(Conjunction(binaryOperationOnA, Identity(x, f))))))
    }
  }

  "a property requiring a related object" should {
    "be restated in terms of the qualifier's variable, with the object as a premise" in {
      // The object's variable comes before the qualifier's
      val e = TermVariablePlaceholder("e", 1)
      val set = TermVariablePlaceholder("A", 2)
      val operationOnSet = Conjunction(BinaryOperation(f), BinaryOperationOn(f, set))
      val Seq(version) = Invertible.qualifiedVersions
      (version.definingStatement must beEqualTo(invertibilityCondition(set, e))) and
        (version.constructionInference.premises must beEqualTo(Seq(operationOnSet, Identity(e, f), invertibilityCondition(set, e)))) and
        (version.constructionInference.conclusion must beEqualTo(Invertible(f))) and
        (version.deconstructionInference.premises must beEqualTo(Seq(Invertible(f), operationOnSet, Identity(e, f)))) and
        (version.deconstructionInference.conclusion must beEqualTo(invertibilityCondition(set, e))) and
        (version.deconstructionInference.variableDefinitions.terms.map(_.name) must beEqualTo(Seq("f", "e", "A")))
    }

    "not deconstruct the conclusion of either construction again" in {
      given AvailableEntries = entriesWithIdentity
      val constructions = Seq(Invertible.parentObjectsDefinition.get.constructionInference, Invertible.qualifiedVersions.head.constructionInference)
      constructions.map(ExtractionCalculator.getInferenceExtractions(_).map(_.extractionDefinition.extractionInferences)) must beEqualTo(Seq(Seq(Nil), Seq(Nil)))
    }

    "give the unqualified condition for a particular identity, and apply it" in {
      given AvailableEntries = entriesWithIdentity
      val premises = Seq(Invertible(f), Identity(x, f))
      given stepContext: StepContext = createBaseStepContext(premises)
      val extraction = extractionsStartingWith(Invertible(f), Invertible.parentObjectsDefinition.get.deconstructionInference)
        .find(_.conclusion == invertibilityCondition(BaseSet(f), newA)).get
      val (conclusion, step, targets) = ExtractionApplier.getPremiseExtractionStepWithPremises(
        stepContext.premises.head,
        extraction,
        Substitutions(Nil, Seq(f, A, x, y, x)),
        None,
        None
      ).get

      (extraction.premises must beEqualTo(Seq(Identity(newA, f)))) and
        (conclusion must beEqualTo(invertibilityCondition(BaseSet(f), x))) and
        (targets.map(_.statement) must beEmpty) and
        (step.get must beStepThatMakesValidAndCompleteTheorem(premises, conclusion))
    }

    "give the condition for a particular identity, taking the qualifier and the identity as premises" in {
      given AvailableEntries = entriesWithIdentity
      val premises = Seq(invertibleBinaryOperationOnAWithIdentityX)
      given stepContext: StepContext = createBaseStepContext(premises)
      val deconstruction = Invertible.qualifiedVersions.head.deconstructionInference
      val extraction = ExtractionCalculator.getPremiseExtractions(premises.head)
        .filter(_.extractionDefinition.extractionInferences.contains(deconstruction))
        .find(_.conclusion == invertibilityCondition(newB, newA)).get
      val (conclusion, step, targets) = ExtractionApplier.getPremiseExtractionStepWithPremises(
        stepContext.premises.head,
        extraction,
        Substitutions(Nil, Seq(f, A, x, y, x, A)),
        None,
        None
      ).get

      (extraction.premises must beEqualTo(Seq(Conjunction(BinaryOperation(f), BinaryOperationOn(f, newB)), Identity(newA, f)))) and
        (conclusion must beEqualTo(invertibilityCondition(A, x))) and
        (targets.map(_.statement) must beEmpty) and
        (step.get must beStepThatMakesValidAndCompleteTheorem(premises, conclusion))
    }
  }

  "a type relation mentioning terms fixed by qualifiers on both types" should {
    // In the relation's definition, ∘ is t0 and ∗ is t1, so the shared qualifier variable is t2
    val sharedSet = TermVariablePlaceholder("A", 2)
    def distributivityCondition(set: Term): Statement = {
      ForAllIn("a", set)(ForAllIn("b", set)(ForAllIn("c", set)(
        Conjunction(
          Equals(Apply(a, Pair($.^^, Apply(b, Pair($.^, $)))), Apply(b, Pair(Apply(a, Pair($.^^, $.^)), Apply(a, Pair($.^^, $))))),
          Equals(Apply(a, Pair(Apply(b, Pair($.^^, $.^)), $)), Apply(b, Pair(Apply(a, Pair($.^^, $)), Apply(a, Pair($.^, $)))))))))
    }
    val firstOperationOnSet = Conjunction(BinaryOperation(a), BinaryOperationOn(a, sharedSet))
    val secondOperationOnSet = Conjunction(BinaryOperation(b), BinaryOperationOn(b, sharedSet))

    "restate the definition with a shared qualifier variable, dropping the equation between the fixed terms" in {
      Distributive.definingStatement must beEqualTo(Conjunction(Equals(BaseSet(a), BaseSet(b)), distributivityCondition(BaseSet(a)))) and
        (Distributive.qualifiedVersions.map(v => (v.qualifier, v.definingStatement)) must beEqualTo(Seq((BinaryOperationOn, distributivityCondition(sharedSet)))))
    }

    "have a construction taking both qualifiers, and a deconstruction taking the relation first" in {
      val version = Distributive.qualifiedVersions.head
      val relation = Distributive.statementDefinition(a, b)
      (version.constructionInference.name must beEqualTo("Definition of Distributivity on A")) and
        (version.constructionInference.premises must beEqualTo(Seq(firstOperationOnSet, secondOperationOnSet, distributivityCondition(sharedSet)))) and
        (version.constructionInference.conclusion must beEqualTo(relation)) and
        (version.deconstructionInference.premises must beEqualTo(Seq(relation, firstOperationOnSet, secondOperationOnSet))) and
        (version.deconstructionInference.conclusion must beEqualTo(distributivityCondition(sharedSet))) and
        (Distributive.inferences must contain(allOf[net.prover.model.Inference](version.constructionInference, version.deconstructionInference)))
    }

    "not be restated if the qualifiers' variables aren't equated by the definition" in {
      val withoutEquation = Distributive.copy(definingStatement = distributivityCondition(BaseSet(a)))(
        Distributive.firstDeterminingQualifiers,
        Distributive.secondDeterminingQualifiers)
      withoutEquation.qualifiedVersions must beEmpty
    }

    "not deconstruct the conclusion of the qualified construction again" in {
      val construction = Distributive.qualifiedVersions.head.constructionInference
      ExtractionCalculator.getInferenceExtractions(construction).map(_.extractionDefinition.extractionInferences) must beEqualTo(Seq(Nil))
    }

    // In the spec's own variables, ∘ is f (t0) and ∗ is A (t1), which `a` and `b` stand for in the conditions above
    "extract from the relation, taking the qualifier statements as premises" in {
      given stepContext: StepContext = createBaseStepContext(Seq(Distributive.statementDefinition(f, A)))
      val newSet = TermVariable(4, Nil)
      val deconstruction = Distributive.qualifiedVersions.head.deconstructionInference

      extractionsStartingWith(Distributive.statementDefinition(f, A), deconstruction)
        .filter(_.conclusion == distributivityCondition(newSet))
        .map(_.premises) must beEqualTo(Seq(
          Seq(Conjunction(BinaryOperation(f), BinaryOperationOn(f, newSet)), Conjunction(BinaryOperation(A), BinaryOperationOn(A, newSet)))))
    }

    "apply the extraction from the relation" in {
      val premises = Seq(Distributive.statementDefinition(f, A), Conjunction(BinaryOperation(f), BinaryOperationOn(f, y)), Conjunction(BinaryOperation(A), BinaryOperationOn(A, y)))
      given stepContext: StepContext = createBaseStepContext(premises)
      val extraction = extractionsStartingWith(premises.head, Distributive.qualifiedVersions.head.deconstructionInference)
        .find(_.conclusion == distributivityCondition(TermVariable(4, Nil))).get
      val (conclusion, step, targets) = ExtractionApplier.getPremiseExtractionStepWithPremises(
        stepContext.premises.head,
        extraction,
        Substitutions(Nil, Seq(f, A, x, y, y)),
        None,
        None
      ).get

      (conclusion must beEqualTo(distributivityCondition(y))) and
        (targets.map(_.statement) must beEmpty) and
        (step.get must beStepThatMakesValidAndCompleteTheorem(premises, conclusion))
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
        s"""[{"description":"on A","constructionInferenceId":"${version.constructionInference.id}","deconstructionInferenceId":"${version.deconstructionInference.id}"}]""")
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

    "restate the term's uniqueness" in {
      val function = TermVariablePlaceholder("f", 0)
      val argument = TermVariablePlaceholder("a", 1)
      val unjustifiedApply = applyDefinition(function, argument, Seq(function, argument))
      val predicate = unjustifiedApply.definitionPredicate
      val existsUniquely = createInference("Application Exists Uniquely", unjustifiedApply.premises, ExistsUnique("b")(predicate))
      val apply = unjustifiedApply
        .withDefinition(TermDefinitionEntry.Property(predicate, Justification(existsUniquely.summary)))
        .refreshDerivedContext(defaultAvailableEntriesPlus(existsUniquely))
      val Seq((_, inference)) = apply.qualifiedUniquenessInferences
      val value = TermVariable(2, Nil)
      val (from, to) = (TermVariable(3, Nil), TermVariable(4, Nil))

      inference.name must beEqualTo("Uniqueness of Apply from A to B")
      inference.premises must beEqualTo(Seq(
        Conjunction(Function(function), FunctionFrom(function, from, to)),
        ElementOf(argument, from),
        ElementOf(Pair(argument, value), function)))
      inference.conclusion must beEqualTo(Equals(value, apply.defaultValue))
      inference.variableDefinitions.terms.map(_.name) must beEqualTo(Seq("f", "a", "b", "A", "B"))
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
