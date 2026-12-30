package net.prover.model

import net.prover.model.TestDefinitions._
import net.prover.model.definitions.{Qualifier, TermListAdapter}
import net.prover.model.entries.{Justification, ParentTypeConditions, PropertyDefinitionOnType, RelatedObjectDefinition, RequiredParentObject, RequiredParentObjects, TypeDefinition, TypeQualifierDefinition}
import org.specs2.mutable.Specification

class PropertyDefinitionSpec extends Specification {
  val functionDefinition = TypeDefinition("function", "f", None, None, φ)
  val functionFromDefinition = TypeQualifierDefinition("from", functionDefinition, Qualifier(Seq("A", "B"), Format.Explicit("from A B", Seq("A", "B"), true, true)), None, φ, ConjunctionDefinition)()
  val relationDefinition = TypeDefinition("relation", "R", Some(Qualifier(Seq("A"), Format.Explicit("on A", Seq("A"), true, true))), None, φ)
  val sequenceDefinition = TypeDefinition("sequence", "a", None, None, φ)
  val sequenceOnDefinition = TypeQualifierDefinition("on", sequenceDefinition, Qualifier(Seq("A"), Format.Explicit("on A", Seq("A"), true, true)), None, φ, ConjunctionDefinition)()
  val binaryOperationDefinition = TypeDefinition("binaryOperation", "f", Some(Qualifier(Seq("A"), Format.Explicit("on A", Seq("A"), true, true))), None, φ)
  val identityDefinition = RelatedObjectDefinition("identity", "e", ParentTypeConditions(binaryOperationDefinition, None, None, None, ConjunctionDefinition), None, φ)()
  
  val f = TermVariablePlaceholder("f", 0)
  val A = TermVariablePlaceholder("A", 1)
  val B = TermVariablePlaceholder("B", 2)
  val R= TermVariablePlaceholder("R", 0)

  "defining statement" should {
    "add simple parent type condition with no qualifiers" in {
      val definition = PropertyDefinitionOnType("injective", ParentTypeConditions(functionDefinition, None, None, None, ConjunctionDefinition), None, ψ)()
      definition.statementDefinition.definingStatement must beSome(Conjunction(functionDefinition.statementDefinition(f), ψ))
    }
    "add simple parent type condition with default qualifier on parent" in {
      val definition = PropertyDefinitionOnType("reflexive", ParentTypeConditions(relationDefinition, None, None, None, ConjunctionDefinition), None, ψ)()
      definition.statementDefinition.definingStatement must beSome(Conjunction(relationDefinition.statementDefinition(R, A), ψ))
    }
    "add parent type and qualifier condition with explicit qualifier on parent" in {
      val definition = PropertyDefinitionOnType("surjective", ParentTypeConditions(functionDefinition, Some(functionFromDefinition), None, None, ConjunctionDefinition), None, ψ)()
      definition.statementDefinition.definingStatement must beSome(Conjunction(Conjunction(functionDefinition.statementDefinition(f), functionFromDefinition.statementDefinition(f, A, B)), ψ))
    }
    "add adapted parent type and qualifier condition with explicit qualifier on parent" in {
      val definition = PropertyDefinitionOnType("cauchy", ParentTypeConditions(sequenceDefinition, Some(sequenceOnDefinition), None, Some(TermListAdapter(Nil, Seq(Naturals))), ConjunctionDefinition), None, ψ)()
      definition.statementDefinition.definingStatement must beSome(Conjunction(Conjunction(sequenceDefinition.statementDefinition(a), sequenceOnDefinition.statementDefinition(a, Naturals)), ψ))
    }
    "not be a single statement if there are related objects" in {
      val e = TermVariablePlaceholder("e", 2)
      val identitiesAreUnique = createInference("Identities Are Unique", Nil, Equals(a, b))
      val definition = PropertyDefinitionOnType(
        "invertible",
        ParentTypeConditions(
          binaryOperationDefinition,
          None,
          Some(RequiredParentObjects(Seq(RequiredParentObject(identityDefinition, Justification(identitiesAreUnique.summary))))),
          None,
          ConjunctionDefinition),
        None,
        Conjunction(φ, ψ($)))()
      val parentCondition = binaryOperationDefinition.statementDefinition(f, A)
      val identityCondition = identityDefinition.statementDefinition(e, f, A)
      val specifiedDefinition = Conjunction(φ, ψ(e))
      val parentObjectsDefinition = definition.parentObjectsDefinition.get
      (definition.statementDefinition.definingStatement must beNone) and
        (definition.statementDefinition.inferences must beEmpty) and
        (parentObjectsDefinition.constructionInference.premises must beEqualTo(Seq(parentCondition, identityCondition, specifiedDefinition))) and
        (parentObjectsDefinition.constructionInference.conclusion must beEqualTo(definition.statementDefinition(f, A))) and
        (parentObjectsDefinition.deconstructionInference.premises must beEqualTo(Seq(definition.statementDefinition(f, A), identityCondition))) and
        (parentObjectsDefinition.deconstructionInference.conclusion must beEqualTo(specifiedDefinition)) and
        (parentObjectsDefinition.constructionInference.variableDefinitions.terms.map(_.name) must beEqualTo(Seq("f", "A", "e"))) and
        (definition.inferences must contain(allOf[Inference](parentObjectsDefinition.constructionInference, parentObjectsDefinition.deconstructionInference)))
    }
    "specify each related object separately if there are several" in {
      val zeroDefinition = RelatedObjectDefinition("zero", "z", ParentTypeConditions(binaryOperationDefinition, None, None, None, ConjunctionDefinition), None, φ)()
      val justification = Justification(createInference("Unique", Nil, Equals(a, b)).summary)
      val definition = PropertyDefinitionOnType(
        "distinct",
        ParentTypeConditions(
          binaryOperationDefinition,
          None,
          Some(RequiredParentObjects(Seq(RequiredParentObject(identityDefinition, justification), RequiredParentObject(zeroDefinition, justification)))),
          None,
          ConjunctionDefinition),
        None,
        // Inside another quantifier, the first object is the outermost
        ForAll("x")(Conjunction(ElementOf($.^^, $), ElementOf($.^, $))))()
      val e = TermVariablePlaceholder("e", 2)
      val z = TermVariablePlaceholder("z", 3)
      val deconstruction = definition.parentObjectsDefinition.get.deconstructionInference
      (deconstruction.premises must beEqualTo(Seq(
        definition.statementDefinition(f, A), identityDefinition.statementDefinition(e, f, A), zeroDefinition.statementDefinition(z, f, A)))) and
        (deconstruction.conclusion must beEqualTo(ForAll("x")(Conjunction(ElementOf(e, $), ElementOf(z, $)))))
    }
  }
}
