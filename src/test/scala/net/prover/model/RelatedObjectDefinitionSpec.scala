package net.prover.model

import net.prover.model.TestDefinitions.*
import net.prover.model.TestDefinitions.given
import net.prover.model.definitions.Qualifier
import net.prover.model.entries.{ChapterEntry, ParentTypeConditions, RelatedObjectDefinition, TypeDefinition}
import org.specs2.execute.Result
import org.specs2.mutable.Specification

class RelatedObjectDefinitionSpec extends Specification {

  private def testParsingAndSerialization(
    relatedObjectDefinition: RelatedObjectDefinition)(
    using availableEntries: AvailableEntries
  ): Result = {
    val serializedDefinition = relatedObjectDefinition.serializedLines.mkString("\n")
    val reparsedDefinition = ChapterEntry.parser.parseAndDiscard(serializedDefinition)
    reparsedDefinition must beEqualTo(relatedObjectDefinition)
  }

  val e = TermVariablePlaceholder("e", 0)
  val f = TermVariablePlaceholder("f", 1)
  val A = TermVariablePlaceholder("A", 2)

  val binaryOperationDefinition = TypeDefinition("binaryOperation", "f", Some(Qualifier(Seq("A"), Format.Explicit("on A", Seq("A"), true, true))), Some("binary Operation"), φ)

  "related object definition parser" should {
    "serialize and parse a definition correctly" in {
      val definition = RelatedObjectDefinition(
        "identity",
        "e",
        ParentTypeConditions(
          binaryOperationDefinition,
          None,
          None,
          None,
          ConjunctionDefinition),
        None,
        ForAllIn("a", A)(Conjunction(Equals(Apply(f, Pair($, e)), $), Equals(Apply(f, Pair(e, $)), $))))()
      testParsingAndSerialization(definition)(using defaultAvailableEntriesPlus(binaryOperationDefinition))
    }
  }
}
