package net.prover.books.management

import net.prover.exceptions.BadRequestException
import net.prover.model.Format
import net.prover.model.TestDefinitions.*
import net.prover.model.entries.{ChapterEntry, TermDefinitionEntry, TermJustification}
import org.specs2.mutable.Specification

import scala.util.{Failure, Success, Try}

class CheckTermJustificationsSpec extends Specification with QualifiedBookFixtures {
  private val predicate = ElementOf($, Naturals)
  private val exists = createInference("Natural Exists", Nil, ExistsUnique("n")(predicate))
  private val existsAndMore = createInference("Natural Exists and More", Nil, Conjunction(Equals(a, a), ExistsUnique("n")(predicate)))
  private def createTermWithJustification(justification: TermJustification): TermDefinitionEntry = {
    simpleTermDefinition("N", Nil, Format.default(0)).withDefinition(TermDefinitionEntry.Property(predicate, justification))
  }
  private val directTerm = createTermWithJustification(TermJustification(exists.summary))
  private val extractedTerm = createTermWithJustification(TermJustification.find(existsAndMore.id, Nil, predicate)(defaultAvailableEntriesPlus(existsAndMore)).get)
  private val equalTerm = simpleTermDefinition("Z", Nil, Format.default(0), Nil, Equals($, EmptySet))

  // For when the other terms would be rejected first
  private def withoutOtherTerms(entries: Seq[ChapterEntry]): Seq[ChapterEntry] = entries.filterNot(_.isInstanceOf[TermDefinitionEntry])
  private def checkTermJustificationsInEntries(entries: Seq[ChapterEntry]): Try[Unit] = CheckTermJustifications(context(entries))
  private def beBadRequestWithMessage(message: String) = beLike[Try[Unit]] { case Failure(BadRequestException(actual)) => actual must contain(message) }

  "checking term justifications" should {
    "allow valid justifications" in {
      checkTermJustificationsInEntries(defaultEntries ++ Seq(exists, directTerm, equalTerm)) must beEqualTo(Success(()))
      checkTermJustificationsInEntries(defaultEntries ++ Seq(existsAndMore, extractedTerm)) must beEqualTo(Success(()))
    }
    "reject a justification that's missing or after the term" in {
      checkTermJustificationsInEntries(defaultEntries :+ directTerm) must beBadRequestWithMessage("""the definition of "N" would be invalid: Could not find justification inference""")
      checkTermJustificationsInEntries(defaultEntries ++ Seq(directTerm, exists)) must beBadRequestWithMessage("Could not find justification inference")
    }
    "reject a justification that no longer matches the definition" in {
      val changedTerm = directTerm.withDefinition(TermDefinitionEntry.Property(ElementOf($, Integers), directTerm.justification.get))
      checkTermJustificationsInEntries(defaultEntries ++ Seq(exists, changedTerm)) must beBadRequestWithMessage("does not justify this definition")
    }
    "reject a justification that proves existence but not uniqueness" in {
      val existsWithoutUniqueness = createInference("Natural Exists Without Uniqueness", Nil, Exists("n")(predicate))
      val termWithoutUniqueness = createTermWithJustification(TermJustification(existsWithoutUniqueness.summary))
      checkTermJustificationsInEntries(defaultEntries ++ Seq(existsWithoutUniqueness, termWithoutUniqueness)) must beBadRequestWithMessage("does not justify this definition")
    }
    "reject a justification when equality or uniqueness can no longer be recognised" in {
      checkTermJustificationsInEntries(withoutOtherTerms(withEntry(defaultEntries, Equals.copy(attributes = Nil), Equals)) ++ Seq(exists, directTerm)) must
        beBadRequestWithMessage("Definition by a property is not possible without equality")
      checkTermJustificationsInEntries(withoutOtherTerms(withEntry(defaultEntries, ExistsUniqueDefinition.copy(attributes = Nil), ExistsUniqueDefinition)) ++ Seq(exists, directTerm)) must
        beBadRequestWithMessage("does not justify this definition")
    }
    "reject an extraction that no longer exists" in {
      checkTermJustificationsInEntries(without(defaultEntries, extractRightConjunct) ++ Seq(existsAndMore, extractedTerm)) must beBadRequestWithMessage("Could not find extraction of 'Natural Exists and More'")
    }
    "reject an equality when equality can no longer be recognised" in {
      checkTermJustificationsInEntries(withoutOtherTerms(withEntry(defaultEntries, Equals.copy(attributes = Nil), Equals)) :+ equalTerm) must beBadRequestWithMessage("would be invalid: Definition by equality")
    }
  }

  "refreshing a term's justification" should {
    "only replace the term if an inference was renamed" in {
      directTerm.refreshDerivedContext(defaultAvailableEntriesPlus(exists)) must be(directTerm)
      val refreshedTerm = directTerm.refreshDerivedContext(defaultAvailableEntriesPlus(exists.copy(name = "Renamed")))
      refreshedTerm.justification.map(_.inference.name) must beSome("Renamed")
    }
  }
}
