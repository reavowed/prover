package net.prover.controllers

import net.prover.controllers.StepRewriteController.{InferenceRewriteSuggestion, PremiseSuggestion, RewritePath}
import net.prover.controllers.models.{PathData, PremiseRewrite}
import net.prover.model.TestDefinitions.*
import net.prover.model.expressions.Statement
import net.prover.model.proof.{Step, StepContext, StepReference}
import net.prover.model.{AvailableEntries, TermVariablePlaceholder, TestDefinitions, VariableDefinitions}
import net.prover.proving.extraction.ExtractionDefinition
import org.springframework.http.ResponseEntity

import scala.util.Success

class StepRewriteSpec extends ControllerSpec {

  val lessThan = TestDefinitions.lessThan // prevent clash between this definition and the specs2 matcher of the same name

  given availableEntries: AvailableEntries = defaultAvailableEntries
  given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 1, ψ -> 0), Seq(a -> 0, b -> 0, c -> 0, d -> 0))

  "proving a step" should {
    "rewrite target using a direct premise" in {
      given service: BookService = mock[BookService]
      mockReplaceStepsForSimpleReplacement(service)
      val controller = new StepRewriteController

      val equalityPremise = Equals(a, b)

      controller.rewriteManually(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(rewrite(equalityPremise, Seq(0)))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex - 1) :+ target(equalityPremise) :+ target(φ(a)),
        fillerSteps(stepIndex - 1) :+ target(equalityPremise) :+
          target(φ(b)) :+
          rewriteStep(
            reversed(assertion(reverseEquality, Nil, Seq(a, b))),
            assertion(substitutionOfEquals, Seq(φ($)), Seq(b, a))))
    }

    "rewrite target using a reversed premise" in {
      given service: BookService = mock[BookService]
      mockReplaceStepsForSimpleReplacement(service)
      val controller = new StepRewriteController

      val equalityPremise = Equals(a, b)

      controller.rewriteManually(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(rewrite(Equals(b, a), Seq(0)))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex - 1) :+ target(equalityPremise) :+ target(φ(b)),
        fillerSteps(stepIndex - 1) :+ target(equalityPremise) :+
          target(φ(a)) :+
          assertion(substitutionOfEquals, Seq(φ($)), Seq(a, b)))
    }

    "rewrite premise using a direct premise" in {
      given service: BookService = mock[BookService]
      mockReplaceStepsForInsertion(service)
      val controller = new StepRewriteController

      val equalityPremise = Equals(a, b)
      val premiseToRewrite = φ(a)

      controller.rewritePremise(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        PremiseRewrite(
          premiseToRewrite.serialized,
          Seq(Seq(rewrite(equalityPremise, Seq(0))))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex - 2) :+ target(equalityPremise) :+ target(premiseToRewrite) :+ target(ψ),
        fillerSteps(stepIndex - 2) :+ target(equalityPremise) :+ target(premiseToRewrite) :+
          assertion(substitutionOfEquals, Seq(φ($)), Seq(a, b)) :+
          target(ψ))
    }

    "rewrite premise using a reversed premise" in {
      given service: BookService = mock[BookService]
      mockReplaceStepsForInsertion(service)
      val controller = new StepRewriteController

      val equalityPremise = Equals(a, b)
      val premiseToRewrite = φ(b)

      controller.rewritePremise(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        PremiseRewrite(
          premiseToRewrite.serialized,
          Seq(Seq(rewrite(Equals(b, a), Seq(0))))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex - 2) :+ target(equalityPremise) :+ target(premiseToRewrite) :+ target(ψ),
        fillerSteps(stepIndex - 2) :+ target(equalityPremise) :+ target(premiseToRewrite) :+
          rewriteStep(
            reversed(assertion(reverseEquality, Nil, Seq(a, b))),
            assertion(substitutionOfEquals, Seq(φ($)), Seq(b, a))) :+
          target(ψ))
    }

    "rewrite left using a direct premise" in {
      given service: BookService = mock[BookService]
      mockReplaceStepsForInsertionAndMultipleReplacement(service)
      val controller = new StepRewriteController

      val equalityPremise = Equals(b, Zero)

      controller.rewriteLeft(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(rewrite(equalityPremise, Seq(1, 1)))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex - 1) :+
          target(equalityPremise) :+
          target(lessThan(add(a, b), c)),
        fillerSteps(stepIndex - 1) :+
          target(equalityPremise) :+
          assertion(substitutionOfEqualsIntoFunction, Nil, Seq(b, Zero, add(a, $))) :+
          target(lessThan(add(a, Zero), c)) :+
          rewriteStep(
            reversed(assertion(reverseEquality, Nil, Seq(add(a, b), add(a, Zero)))),
            assertion(substitutionOfEquals, Seq(lessThan($, c)), Seq(add(a, Zero), add(a, b)))))
    }

    "rewrite left using a reversed premise" in {
      given service: BookService = mock[BookService]
      mockReplaceStepsForInsertionAndMultipleReplacement(service)
      val controller = new StepRewriteController

      val equalityPremise = Equals(Zero, b)

      controller.rewriteLeft(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(rewrite(Equals(b, Zero), Seq(1, 1)))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex - 1) :+
          target(equalityPremise) :+
          target(lessThan(add(a, b), c)),
        fillerSteps(stepIndex - 1) :+
          target(equalityPremise) :+
          rewriteStep(
            reversed(assertion(reverseEquality, Nil, Seq(Zero, b))),
            assertion(substitutionOfEqualsIntoFunction, Nil, Seq(b, Zero, add(a, $)))) :+
          target(lessThan(add(a, Zero), c)) :+
          rewriteStep(
            reversed(assertion(reverseEquality, Nil, Seq(add(a, b), add(a, Zero)))),
            assertion(substitutionOfEquals, Seq(lessThan($, c)), Seq(add(a, Zero), add(a, b)))))
    }

    "rewrite right using a direct premise" in {
      given service: BookService = mock[BookService]
      mockReplaceStepsForInsertionAndMultipleReplacement(service)
      val controller = new StepRewriteController

      val equalityPremise = Equals(c, Zero)

      controller.rewriteRight(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(rewrite(equalityPremise, Seq(1, 1)))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex - 1) :+
          target(equalityPremise) :+
          target(lessThan(a, add(b, c))),
        fillerSteps(stepIndex - 1) :+
          target(equalityPremise) :+
          target(lessThan(a, add(b, Zero))) :+
          rewriteStep(
            reversed(assertion(reverseEquality, Nil, Seq(c, Zero))),
            assertion(substitutionOfEqualsIntoFunction, Nil, Seq(Zero, c, add(b, $)))) :+
          assertion(substitutionOfEquals, Seq(lessThan(a, $)), Seq(add(b, Zero), add(b, c))))
    }

    "rewrite right using a reversed premise" in {
      given service: BookService = mock[BookService]
      mockReplaceStepsForInsertionAndMultipleReplacement(service)
      val controller = new StepRewriteController

      val equalityPremise = Equals(Zero, c)

      controller.rewriteRight(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(rewrite(Equals(c, Zero), Seq(1, 1)))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex - 1) :+
          target(equalityPremise) :+
          target(lessThan(a, add(b, c))),
        fillerSteps(stepIndex - 1) :+
          target(equalityPremise) :+
          target(lessThan(a, add(b, Zero))) :+
          assertion(substitutionOfEqualsIntoFunction, Nil, Seq(Zero, c, add(b, $))) :+
          assertion(substitutionOfEquals, Seq(lessThan(a, $)), Seq(add(b, Zero), add(b, c))))
    }

    "get rewrite suggestions using a generalized deduction premise" in {
      val A = TermVariablePlaceholder("A", 0)
      val B = TermVariablePlaceholder("B", 1)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(A -> 0, B -> 0))

      given service: BookService = mock[BookService]
      val controller = new StepRewriteController

      val statement = ForAll("x")(Implication(ElementOf($, Product(A, B)), Equals($, Zero)))
      given stepContext: StepContext = createOuterStepContext(Nil)

      service.findStep[Step](bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath)) returns
       Success(createTargetStepWithContext(statement))

      val responseEntity = controller.getSuggestions(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        "",
        statement.serialized,
        ""
      ).asInstanceOf[ResponseEntity[Seq[InferenceRewriteSuggestion]]]

      responseEntity.getBody must beAnInstanceOf[Seq[InferenceRewriteSuggestion]]

      responseEntity.getBody must contain { (inferenceSuggestion: InferenceRewriteSuggestion) =>
        inferenceSuggestion.inference must beEqualTo(elementOfCartesianProductFromCoordinates)
        inferenceSuggestion.rewriteSuggestions.map(_.path) must contain(Seq(0, 1, 0))
      }
    }

    def getInferenceSuggestions(target: Statement, searchText: String)(using StepContext, VariableDefinitions): Seq[InferenceRewriteSuggestion] = {
      given service: BookService = mock[BookService]
      val controller = new StepRewriteController
      service.findStep[Step](bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath)) returns
        Success(createTargetStepWithContext(target))
      controller.getSuggestions(bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath), searchText, target.serialized, "")
        .asInstanceOf[ResponseEntity[Seq[InferenceRewriteSuggestion]]]
        .getBody
    }

    "give the bound variables of the unwrapped generalizations with an inference suggestion" in {
      given StepContext = createOuterStepContext(Seq("x"))
      val target = ForAll("y")(ElementOf(First(Pair($, $.^)), a))
      getInferenceSuggestions(target, firstElement.name) must beEqualTo(Seq(
        InferenceRewriteSuggestion(
          firstElement.summary,
          ExtractionDefinition.Empty.serialized,
          First(Pair($, $.^)),
          $,
          Seq(Seq("y")),
          Seq(RewritePath(Seq(0, 0), $)))))
    }

    "give both sides of an inference suggestion outside a binder that can't be unwrapped" in {
      given StepContext = createOuterStepContext(Seq("x"))
      val target = Exists("y")(ElementOf(First(Pair($.^, a)), $))
      getInferenceSuggestions(target, firstElement.name) must beEqualTo(Seq(
        InferenceRewriteSuggestion(
          firstElement.summary,
          ExtractionDefinition.Empty.serialized,
          First(Pair($, a)),
          $,
          Nil,
          Seq(RewritePath(Seq(0, 0), $.^)))))
    }

    "not combine inference suggestions for different bound variables" in {
      given StepContext = createOuterStepContext(Seq("x"))
      val target = Implication(ElementOf(First(Pair($, a)), b), ForAll("y")(ElementOf(First(Pair($, a)), b)))
      getInferenceSuggestions(target, firstElement.name).map(s => (s.additionalBoundVariables, s.rewriteSuggestions)) must beEqualTo(Seq(
        (Nil, Seq(RewritePath(Seq(0, 0), $))),
        (Seq(Seq("y")), Seq(RewritePath(Seq(1, 0, 0), $)))))
    }

    "combine inference suggestions for the same term at different depths" in {
      given StepContext = createOuterStepContext(Seq("x"))
      val target = Conjunction(ElementOf(First(Pair($, a)), b), Exists("y")(ElementOf(First(Pair($.^, a)), b)))
      getInferenceSuggestions(target, firstElement.name).map(_.rewriteSuggestions) must beEqualTo(Seq(
        Seq(RewritePath(Seq(0, 0), $), RewritePath(Seq(1, 0, 0), $.^))))
    }

    "not suggest rewriting a term to itself using an inference" in {
      given StepContext = createOuterStepContext(Nil)
      getInferenceSuggestions(φ(a), equalityIsReflexive.name) must beEmpty
    }

    "not suggest rewriting a term to itself using an inference inside a binder" in {
      given StepContext = createOuterStepContext(Seq("x"))
      getInferenceSuggestions(Exists("y")(ElementOf($.^, $)), equalityIsReflexive.name) must beEmpty
    }

    "not suggest rewriting using the uniqueness of a term" in {
      val emptinessPremise = ForAll("x")(Negation(ElementOf($, a)))
      given StepContext = createOuterStepContext(Nil).addPremise(emptinessPremise, StepReference(outerStepPath :+ (stepIndex - 1)))
      getInferenceSuggestions(φ(a), EmptySetDefinition.uniquenessInference.get.name) must beEmpty
    }

    "not suggest rewriting a term to itself using a premise" in {
      given service: BookService = mock[BookService]
      val controller = new StepRewriteController
      given StepContext = createOuterStepContext(Nil).addPremise(Equals(a, a), StepReference(outerStepPath :+ (stepIndex - 1)))
      service.findStep[Step](bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath)) returns
        Success(createTargetStepWithContext(φ(a)))

      controller.getRewritePremiseSuggestions(bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath), φ(a).serialized, "")
        .asInstanceOf[ResponseEntity[Seq[PremiseSuggestion]]]
        .getBody must beEmpty
    }

    "apply rewrite using a generalized deduction premise" in {
      val A = TermVariablePlaceholder("A", 0)
      val B = TermVariablePlaceholder("B", 1)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(A -> 0, B -> 0))

      given service: BookService = mock[BookService]
      mockReplaceStepsForSimpleReplacement(service)
      val controller = new StepRewriteController

      val statement = ForAll("x")(Implication(ElementOf($, Product(A, B)), Equals($, Zero)))

      controller.rewriteManually(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(rewrite(elementOfCartesianProductFromCoordinates, Seq(0, 1, 0), ExtractionDefinition.Empty))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex) :+ target(statement),
        fillerSteps(stepIndex) :+
          target(ForAll("x")(Implication(ElementOf($, Product(A, B)), Equals(Pair(First($), Second($)), Zero)))) :+
          elided(elementOfCartesianProductFromCoordinates, Seq(
            generalization("x", Seq(
              deduction(ElementOf($, Product(A, B)), Seq(
                existingStatementExtraction(Seq(
                  assertion(specification, Seq(Implication(ElementOf($.^, Product(A, B)), Equals(Pair(First($.^), Second($.^)), Zero))), Seq($)),
                  assertion(modusPonens, Seq(ElementOf($, Product(A, B)), Equals(Pair(First($), Second($)), Zero)), Nil))),
                rewriteStep(
                  Seq(knownPremise(ElementOf($, Product(A, B)))),
                  inferenceExtraction(
                    assertion(elementOfCartesianProductFromCoordinates, Nil, Seq($, A, B)),
                    Seq(
                      assertion(reverseEquality, Nil, Seq($, Pair(First($), Second($)))))),
                  assertion(substitutionOfEquals, Seq(Equals($.^, Zero)), Seq(Pair(First($), Second($)), $))))))))))
    }

    "apply multiple rewrites using a generalized deduction premise at depth" in {
      val A = TermVariablePlaceholder("A", 0)
      val B = TermVariablePlaceholder("B", 1)
      val C = TermVariablePlaceholder("C", 2)
      val D = TermVariablePlaceholder("D", 3)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(A -> 0, B -> 0, C -> 0, D -> 0))

      given service: BookService = mock[BookService]
      mockReplaceStepsForSimpleReplacement(service)
      val controller = new StepRewriteController

      val statement = ForAll("x")(Implication(ElementOf($, Product(A, B)), ForAll("y")(Implication(ElementOf($, Product(C, D)), Equals(Pair($.^, $), $.^^)))))

      controller.rewriteManually(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(
          rewrite(elementOfCartesianProductFromCoordinates, Seq(0, 1, 0, 1, 0, 0), ExtractionDefinition.Empty),
          rewrite(elementOfCartesianProductFromCoordinates, Seq(0, 1, 0, 1, 0, 1), ExtractionDefinition.Empty))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex) :+ target(statement),
        fillerSteps(stepIndex) :+
          target(ForAll("x")(Implication(ElementOf($, Product(A, B)), ForAll("y")(Implication(ElementOf($, Product(C, D)), Equals(Pair(Pair(First($.^), Second($.^)), Pair(First($), Second($))), $.^^)))))) :+
          elided(elementOfCartesianProductFromCoordinates, Seq(
            elided(elementOfCartesianProductFromCoordinates, Seq(
              generalization("x", Seq(
                deduction(ElementOf($, Product(A, B)), Seq(
                  existingStatementExtraction(Seq(
                    assertion(specification, Seq(Implication(ElementOf($.^^, Product(A, B)), ForAll("y")(Implication(ElementOf($, Product(C, D)), Equals(Pair(Pair(First($.^^^), Second($.^^^)), Pair(First($), Second($))), $.^^))))), Seq($)),
                    assertion(modusPonens, Seq(ElementOf($, Product(A, B)), ForAll("y")(Implication(ElementOf($, Product(C, D)), Equals(Pair(Pair(First($.^), Second($.^)), Pair(First($), Second($))), $.^^)))), Nil))),
                  rewriteStep(
                    Seq(knownPremise(ElementOf($.^, Product(A, B)))),
                    inferenceExtraction(
                      assertion(elementOfCartesianProductFromCoordinates, Nil, Seq($, A, B)),
                      Seq(
                        assertion(reverseEquality, Nil, Seq($, Pair(First($), Second($)))))),
                    assertion(substitutionOfEquals, Seq(ForAll("y")(Implication(ElementOf($, Product(C, D)), Equals(Pair($.^^^, Pair(First($), Second($))), $.^^)))), Seq(Pair(First($), Second($)), $))))))))),
            elided(elementOfCartesianProductFromCoordinates, Seq(
              generalization("x", Seq(
                deduction(ElementOf($, Product(A, B)), Seq(
                  generalization("y", Seq(
                    deduction(ElementOf($, Product(C, D)), Seq(
                      existingStatementExtraction(Seq(
                        assertion(specification, Seq(Implication(ElementOf($.^^^, Product(A, B)), ForAll("y")(Implication(ElementOf($, Product(C, D)), Equals(Pair($.^^^^, Pair(First($), Second($))), $.^^^))))), Seq($.^)),
                        assertion(modusPonens, Seq(ElementOf($.^, Product(A, B)), ForAll("y")(Implication(ElementOf($, Product(C, D)), Equals(Pair($.^^, Pair(First($), Second($))), $.^^^)))), Nil),
                        assertion(specification, Seq(Implication(ElementOf($.^^^, Product(C, D)), Equals(Pair($.^, Pair(First($.^^^), Second($.^^^))), $.^^))), Seq($)),
                        assertion(modusPonens, Seq(ElementOf($, Product(C, D)), Equals(Pair($.^, Pair(First($), Second($))), $.^^)), Nil))),
                      rewriteStep(
                        Seq(knownPremise(ElementOf($, Product(C, D)))),
                        inferenceExtraction(
                          assertion(elementOfCartesianProductFromCoordinates, Nil, Seq($, C, D)),
                          Seq(
                            assertion(reverseEquality, Nil, Seq($, Pair(First($), Second($)))))),
                        assertion(substitutionOfEquals, Seq(Equals(Pair($.^, $.^^^), $.^^)), Seq(Pair(First($), Second($)), $))))))))))))))),
        Seq("f"))
    }

    "apply rewrite to chained statement using a generalized deduction premise" in {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 0), Seq(a -> 0, b -> 0))

      given service: BookService = mock[BookService]
      mockReplaceStepsForInsertionAndMultipleReplacement(service)
      val controller = new StepRewriteController

      val statement = Equivalence(ForAll("x")(Implication(ElementOf($, Product(a, b)), Equals($, Zero))), φ)

      controller.rewriteLeft(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(rewrite(elementOfCartesianProductFromCoordinates, Seq(0, 1, 0), ExtractionDefinition.Empty))))

      checkModifySteps(
        service,
        fillerSteps(stepIndex) :+ target(statement),
        fillerSteps(stepIndex) :+
          elided(elementOfCartesianProductFromCoordinates, Seq(
            generalization("x", Seq(
              deduction(ElementOf($, Product(a, b)), Seq(
                rewriteStep(
                  Seq(knownPremise(ElementOf($, Product(a, b)))),
                  assertion(elementOfCartesianProductFromCoordinates, Nil, Seq($, a, b)),
                  assertion(equivalenceOfSubstitutedEquals, Seq(Equals($.^, Zero)), Seq($, Pair(First($), Second($))))))),
              assertion(distributeImplicationOverEquivalence, Seq(ElementOf($, Product(a, b)), Equals($, Zero), Equals(Pair(First($), Second($)), Zero)), Nil))),
            assertion(distributeUniversalQuantifierOverEquivalence, Seq(Implication(ElementOf($, Product(a, b)), Equals($, Zero)), Implication(ElementOf($, Product(a, b)), Equals(Pair(First($), Second($)), Zero))), Nil))) :+
          target(Equivalence(ForAll("x")(Implication(ElementOf($, Product(a, b)), Equals(Pair(First($), Second($)), Zero))), φ)) :+
          assertion(
            equivalenceIsTransitive,
            Seq(
              ForAll("x")(Implication(ElementOf($, Product(a, b)), Equals($, Zero))),
              ForAll("x")(Implication(ElementOf($, Product(a, b)), Equals(Pair(First($), Second($)), Zero))),
              φ),
            Nil))
    }

    "apply multiple rewrites to chained statement using a generalized deduction premise at depth" in {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 0), Seq(a -> 0, b -> 0, c -> 0, d -> 0))

      given service: BookService = mock[BookService]
      mockReplaceStepsForInsertionAndMultipleReplacement(service)
      val controller = new StepRewriteController

      val statement = Equivalence(ForAll("x")(Implication(ElementOf($, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair($.^, $), $.^^))))), φ)

      controller.rewriteLeft(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(
          rewrite(elementOfCartesianProductFromCoordinates, Seq(0, 1, 0, 1, 0, 0), ExtractionDefinition.Empty),
          rewrite(elementOfCartesianProductFromCoordinates, Seq(0, 1, 0, 1, 0, 1), ExtractionDefinition.Empty))))

      checkModifySteps(
        service,
        fillerSteps(stepIndex) :+ target(statement),
        fillerSteps(stepIndex) :+
          elided(elementOfCartesianProductFromCoordinates, Seq(
            elided(elementOfCartesianProductFromCoordinates, Seq(
              generalization("x", Seq(
                deduction(ElementOf($, Product(a, b)), Seq(
                  rewriteStep(
                    Seq(knownPremise(ElementOf($.^, Product(a, b)))),
                    assertion(elementOfCartesianProductFromCoordinates, Nil, Seq($, a, b)),
                    assertion(equivalenceOfSubstitutedEquals, Seq(ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair($.^^^, $), $.^^)))), Seq($, Pair(First($), Second($))))))),
                assertion(
                  distributeImplicationOverEquivalence,
                  Seq(
                    ElementOf($, Product(a, b)),
                    ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair($.^, $), $.^^))),
                    ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair(Pair(First($.^), Second($.^)), $), $.^^)))),
                  Nil))),
              assertion(
                distributeUniversalQuantifierOverEquivalence,
                Seq(
                  Implication(ElementOf($.^, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair($.^^, $), $.^)))),
                  Implication(ElementOf($.^, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair(Pair(First($.^^), Second($.^^)), $), $.^))))),
                Nil))),
            elided(elementOfCartesianProductFromCoordinates, Seq(
              generalization("x", Seq(
                deduction(ElementOf($, Product(a, b)), Seq(
                  generalization("y", Seq(
                    deduction(ElementOf($, Product(c, d)), Seq(
                      rewriteStep(
                        Seq(knownPremise(ElementOf($, Product(c, d)))),
                        assertion(elementOfCartesianProductFromCoordinates, Nil, Seq($, c, d)),
                        assertion(equivalenceOfSubstitutedEquals, Seq(Equals(Pair(Pair(First($.^), Second($.^)), $.^^^), $.^^)), Seq($, Pair(First($), Second($))))))),
                    assertion(
                      distributeImplicationOverEquivalence,
                      Seq(
                        ElementOf($, Product(c, d)),
                        Equals(Pair(Pair(First($.^), Second($.^)), $), $.^^),
                        Equals(Pair(Pair(First($.^), Second($.^)), Pair(First($), Second($))), $.^^)),
                      Nil))),
                  assertion(
                    distributeUniversalQuantifierOverEquivalence,
                    Seq(
                      Implication(ElementOf($.^^, Product(c, d)), Equals(Pair(Pair(First($), Second($)), $.^^), $.^)),
                      Implication(ElementOf($.^^, Product(c, d)), Equals(Pair(Pair(First($), Second($)), Pair(First($.^^), Second($.^^))), $.^))),
                    Nil))),
                assertion(
                  distributeImplicationOverEquivalence,
                  Seq(
                    ElementOf($, Product(a, b)),
                    ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair(Pair(First($.^), Second($.^)), $), $.^^))),
                    ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair(Pair(First($.^), Second($.^)), Pair(First($), Second($))), $.^^)))),
                  Nil))),
              assertion(
                distributeUniversalQuantifierOverEquivalence,
                Seq(
                  Implication(ElementOf($.^, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair(Pair(First($.^^), Second($.^^)), $), $.^)))),
                  Implication(ElementOf($.^, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair(Pair(First($.^^), Second($.^^)), Pair(First($), Second($))), $.^))))),
                Nil))),
            assertion(
              equivalenceIsTransitive,
              Seq(
                ForAll("x")(Implication(ElementOf($, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair($.^, $), $.^^))))),
                ForAll("x")(Implication(ElementOf($, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair(Pair(First($.^), Second($.^)), $), $.^^))))),
                ForAll("x")(Implication(ElementOf($, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair(Pair(First($.^), Second($.^)), Pair(First($), Second($))), $.^^)))))),
              Nil))) :+
          target(Equivalence(ForAll("x")(Implication(ElementOf($, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair(Pair(First($.^), Second($.^)), Pair(First($), Second($))), $.^^))))), φ)) :+
          assertion(
            equivalenceIsTransitive,
            Seq(
              ForAll("x")(Implication(ElementOf($, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair($.^, $), $.^^))))),
              ForAll("x")(Implication(ElementOf($, Product(a, b)), ForAll("y")(Implication(ElementOf($, Product(c, d)), Equals(Pair(Pair(First($.^), Second($.^)), Pair(First($), Second($))), $.^^))))),
              φ),
            Nil),
        Seq("f"))
    }

    "rewrite in a deduction antecedent" in {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 0), Seq(a -> 0, b -> 0))

      given service: BookService = mock[BookService]
      mockReplaceStepsForSimpleReplacement(service)
      val controller = new StepRewriteController

      val statement = ForAll("x")(Implication(ElementOf($, Product(a, b)), Implication(Equals($, Zero), φ)))

      controller.rewriteManually(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(
          rewrite(elementOfCartesianProductFromCoordinates, Seq(0, 1, 0, 0), ExtractionDefinition.Empty))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex) :+ target(statement),
        fillerSteps(stepIndex) :+
          target(ForAll("x")(Implication(ElementOf($, Product(a, b)), Implication(Equals(Pair(First($), Second($)), Zero), φ)))) :+
          elided(elementOfCartesianProductFromCoordinates, Seq(
            generalization("x", Seq(
              deduction(ElementOf($, Product(a, b)), Seq(
                existingStatementExtraction(Seq(
                  assertion(specification, Seq(Implication(ElementOf($.^, Product(a, b)), Implication(Equals(Pair(First($.^), Second($.^)), Zero), φ))), Seq($)),
                  assertion(modusPonens, Seq(ElementOf($, Product(a, b)), Implication(Equals(Pair(First($), Second($)), Zero), φ)), Nil))),
                rewriteStep(
                  Seq(knownPremise(ElementOf($, Product(a, b)))),
                  inferenceExtraction(
                    assertion(elementOfCartesianProductFromCoordinates, Nil, Seq($, a, b)),
                    Seq(
                      assertion(reverseEquality, Nil, Seq($, Pair(First($), Second($)))))),
                  assertion(substitutionOfEquals, Seq(Implication(Equals($.^, Zero), φ)), Seq(Pair(First($), Second($)), $))))))))))
    }

    "correctly increase depth of bound variables when getting rewrite premise suggestions inside a generalization" in {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 2), Seq(a -> 0))

      given service: BookService = mock[BookService]
      val controller = new StepRewriteController

      val premise = Equals($, $.^)
      val premiseReference = StepReference(outerStepPath :+ (stepIndex - 1))
      val target = ForAllIn("x", a)(φ($, $.^))
      given stepContext: StepContext = createOuterStepContext(Seq("a", "b")).addPremise(premise, premiseReference)

      service.findStep[Step](bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath)) returns
        Success(createTargetStepWithContext(target))

      val responseEntity = controller.getRewritePremiseSuggestions(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        target.serialized,
        ""
      ).asInstanceOf[ResponseEntity[Seq[PremiseSuggestion]]]

      responseEntity.getBody must beAnInstanceOf[Seq[PremiseSuggestion]]

      responseEntity.getBody must beEqualTo(Seq(PremiseSuggestion(
        premise,
        Some(premiseReference),
        Seq(RewritePath(Seq(0, 1, 1), $.^^)))))
    }

    "correctly increase depth of bound variables when getting rewrite premise suggestions inside a binder that can't be unwrapped" in {
      given service: BookService = mock[BookService]
      val controller = new StepRewriteController

      val premise = Equals($, $.^)
      val premiseReference = StepReference(outerStepPath :+ (stepIndex - 1))
      val target = ForAll("x")(Exists("y")(ElementOf($.^^, $)))
      given stepContext: StepContext = createOuterStepContext(Seq("a", "b")).addPremise(premise, premiseReference)

      service.findStep[Step](bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath)) returns
        Success(createTargetStepWithContext(target))

      controller.getRewritePremiseSuggestions(bookKey, chapterKey, theoremKey, proofIndex, PathData(stepPath), target.serialized, "")
        .asInstanceOf[ResponseEntity[Seq[PremiseSuggestion]]]
        .getBody must beEqualTo(Seq(PremiseSuggestion(premise, Some(premiseReference), Seq(RewritePath(Seq(0, 0, 0), $.^^^)))))
    }

    "correctly increase depth of bound variables when applying rewrite inside a generalization" in {
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Seq(φ -> 2), Seq(a -> 0))

      given service: BookService = mock[BookService]
      mockReplaceStepsForSimpleReplacement(service)
      val controller = new StepRewriteController

      val boundVariables = Seq("a", "b")
      val premise = Equals($, $.^)
      val premiseReference = StepReference(outerStepPath :+ (stepIndex - 1))
      val statement = ForAllIn("x", a)(φ($, $.^))

      controller.rewriteManually(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(rewrite(premise, Seq(0, 1, 1)))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex - 1) :+ target(premise) :+ target(statement),
        fillerSteps(stepIndex - 1) :+ target(premise) :+ target(ForAllIn("x", a)(φ($, $.^^))) :+
          rewriteStep(
            reversed(assertion(reverseEquality, Nil, Seq($, $.^))),
            assertion(substitutionOfEquals, Seq(ForAllIn("x", a)(φ($, $.^^^))), Seq($.^, $))),
        boundVariables)
    }

    "rewrite using an inference extraction with new variables" in {
      val e = TermVariablePlaceholder("e", 4)
      val F = TermVariablePlaceholder("F", 5)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(a -> 0, b -> 0, c -> 0, d -> 0, e -> 0, F -> 2))

      given service: BookService = mock[BookService]
      mockReplaceStepsForInsertionAndMultipleReplacement(service)
      val controller = new StepRewriteController

      val statement = Equals(F(addZ(a, b), addZ(c, d)), e)
      controller.rewriteLeft(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(
          rewrite(integerAdditionIsCommutative, Seq(0), simpleExtraction(Commutative.deconstructionInference, extractRightConjunct, specification, modusPonens, specification, modusPonens)),
          rewrite(integerAdditionIsCommutative, Seq(1), simpleExtraction(Commutative.deconstructionInference, extractRightConjunct, specification, modusPonens, specification, modusPonens)))))

      checkModifyStepsWithoutProps(
        service,
        fillerSteps(stepIndex - 4) :+ target(ElementOf(a, Integers)) :+ target(ElementOf(b, Integers)) :+ target(ElementOf(c, Integers)) :+ target(ElementOf(d, Integers)) :+ target(statement),
        fillerSteps(stepIndex - 4) :+ target(ElementOf(a, Integers)) :+ target(ElementOf(b, Integers)) :+ target(ElementOf(c, Integers)) :+ target(ElementOf(d, Integers)) :+
          elided(integerAdditionIsCommutative, Seq(
            rewriteStep(
              Seq(
                substituted(
                  knownPremise(ElementOf(a, Integers)),
                  asserted(inferenceExtraction(
                    assertion(IntegerAdditionDefinition.definitionInference, Nil, Nil),
                    Seq(inferenceExtraction(
                      assertion(BinaryOperationOn.deconstructionInference, Nil, Seq(IntegerAddition, Integers)),
                      Seq(assertion(reverseEquality, Nil, Seq(BaseSet(IntegerAddition), Integers))))))),
                  assertion(substitutionOfEquals, Seq(ElementOf(a, $)), Seq(Integers, BaseSet(IntegerAddition)))),
                substituted(
                  knownPremise(ElementOf(b, Integers)),
                  asserted(inferenceExtraction(
                    assertion(IntegerAdditionDefinition.definitionInference, Nil, Nil),
                    Seq(inferenceExtraction(
                      assertion(BinaryOperationOn.deconstructionInference, Nil, Seq(IntegerAddition, Integers)),
                      Seq(assertion(reverseEquality, Nil, Seq(BaseSet(IntegerAddition), Integers))))))),
                  assertion(substitutionOfEquals, Seq(ElementOf(b, $)), Seq(Integers, BaseSet(IntegerAddition))))),
                inferenceExtraction(
                  assertion(integerAdditionIsCommutative, Nil, Nil),
                  Seq(
                    inferenceExtraction(
                      assertion(Commutative.deconstructionInference, Nil, Seq(IntegerAddition)),
                      Seq(
                        assertion(specification, Seq(Implication(ElementOf($, BaseSet(IntegerAddition)), ForAllIn("b", BaseSet(IntegerAddition))(Equals(addZ($.^, $), addZ($, $.^))))), Seq(a)),
                        assertion(modusPonens, Seq(ElementOf(a, BaseSet(IntegerAddition)), ForAllIn("b", BaseSet(IntegerAddition))(Equals(addZ(a, $), addZ($, a)))), Nil),
                        assertion(specification, Seq(Implication(ElementOf($, BaseSet(IntegerAddition)), Equals(addZ(a, $), addZ($, a)))), Seq(b)),
                        assertion(modusPonens, Seq(ElementOf(b, BaseSet(IntegerAddition)), Equals(addZ(a, b), addZ(b, a))), Nil))))),
                assertion(substitutionOfEqualsIntoFunction, Nil, Seq(addZ(a, b), addZ(b, a), F($, addZ(c, d))))),
            rewriteStep(
              Seq(
                substituted(
                  knownPremise(ElementOf(c, Integers)),
                  asserted(inferenceExtraction(
                    assertion(IntegerAdditionDefinition.definitionInference, Nil, Nil),
                    Seq(inferenceExtraction(
                      assertion(BinaryOperationOn.deconstructionInference, Nil, Seq(IntegerAddition, Integers)),
                      Seq(assertion(reverseEquality, Nil, Seq(BaseSet(IntegerAddition), Integers))))))),
                  assertion(substitutionOfEquals, Seq(ElementOf(c, $)), Seq(Integers, BaseSet(IntegerAddition)))),
                substituted(
                  knownPremise(ElementOf(d, Integers)),
                  asserted(inferenceExtraction(
                    assertion(IntegerAdditionDefinition.definitionInference, Nil, Nil),
                    Seq(inferenceExtraction(
                      assertion(BinaryOperationOn.deconstructionInference, Nil, Seq(IntegerAddition, Integers)),
                      Seq(assertion(reverseEquality, Nil, Seq(BaseSet(IntegerAddition), Integers))))))),
                  assertion(substitutionOfEquals, Seq(ElementOf(d, $)), Seq(Integers, BaseSet(IntegerAddition))))),
              inferenceExtraction(
                assertion(integerAdditionIsCommutative, Nil, Nil),
                Seq(
                  inferenceExtraction(
                    assertion(Commutative.deconstructionInference, Nil, Seq(IntegerAddition)),
                    Seq(
                      assertion(specification, Seq(Implication(ElementOf($, BaseSet(IntegerAddition)), ForAllIn("b", BaseSet(IntegerAddition))(Equals(addZ($.^, $), addZ($, $.^))))), Seq(c)),
                      assertion(modusPonens, Seq(ElementOf(c, BaseSet(IntegerAddition)), ForAllIn("b", BaseSet(IntegerAddition))(Equals(addZ(c, $), addZ($, c)))), Nil),
                      assertion(specification, Seq(Implication(ElementOf($, BaseSet(IntegerAddition)), Equals(addZ(c, $), addZ($, c)))), Seq(d)),
                      assertion(modusPonens, Seq(ElementOf(d, BaseSet(IntegerAddition)), Equals(addZ(c, d), addZ(d, c))), Nil))))),
              assertion(substitutionOfEqualsIntoFunction, Nil, Seq(addZ(c, d), addZ(d, c), F(addZ(b, a), $)))),
            assertion(equalityIsTransitive, Nil, Seq(F(addZ(a, b), addZ(c, d)), F(addZ(b, a), addZ(c, d)), F(addZ(b, a), addZ(d, c)))))) :+
          target(Equals(F(addZ(b, a), addZ(d, c)), e)) :+
          assertion(equalityIsTransitive, Nil, Seq(F(addZ(a, b), addZ(c, d)), F(addZ(b, a), addZ(d, c)), e)))
    }

    "rewrite using an inference extraction with a variable that only its premises fix" in {
      // Via "Definition of Commutative on A", the extraction has a variable for A, which is only fixed by its premise
      // "+ℤ is a binary operation on A" - found here from the definition of +ℤ
      val e = TermVariablePlaceholder("e", 4)
      val F = TermVariablePlaceholder("F", 5)
      given variableDefinitions: VariableDefinitions = getVariableDefinitions(Nil, Seq(a -> 0, b -> 0, c -> 0, d -> 0, e -> 0, F -> 2))

      given service: BookService = mock[BookService]
      mockReplaceStepsForInsertionAndMultipleReplacement(service)
      val controller = new StepRewriteController

      val statement = Equals(F(addZ(a, b), addZ(c, d)), e)
      controller.rewriteLeft(
        bookKey,
        chapterKey,
        theoremKey,
        proofIndex,
        PathData(stepPath),
        Seq(Seq(
          rewrite(integerAdditionIsCommutative, Seq(0), simpleExtraction(Commutative.qualifiedVersions.head.deconstructionInference, specification, modusPonens, specification, modusPonens)))))

      checkModifyStepsWithoutPropsWithMatcher(
        service,
        fillerSteps(stepIndex - 4) :+ target(ElementOf(a, Integers)) :+ target(ElementOf(b, Integers)) :+ target(ElementOf(c, Integers)) :+ target(ElementOf(d, Integers)) :+ target(statement),
        beLike[Seq[Step]] { case steps =>
          steps.map(_.statement) must contain(Equals(F(addZ(b, a), addZ(c, d)), e))
        })
    }
  }
}
