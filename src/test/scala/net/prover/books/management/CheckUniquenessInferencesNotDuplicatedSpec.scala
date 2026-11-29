package net.prover.books.management

import net.prover.exceptions.BadRequestException
import net.prover.model.Format
import net.prover.model.TestDefinitions.*
import net.prover.model.entries.{ChapterEntry, TermDefinitionEntry, TermJustification}
import org.specs2.mutable.Specification

import scala.util.{Failure, Success, Try}

class CheckUniquenessInferencesNotDuplicatedSpec extends Specification with QualifiedBookFixtures {
  private val existsUniquely = createInference("Natural Exists Uniquely", Nil, ExistsUnique("n")(ElementOf($, Naturals)))
  private val term = simpleTermDefinition("N", Nil, Format.default(0))
    .withDefinition(TermDefinitionEntry.Property(ElementOf($, Naturals), Some(TermJustification(existsUniquely.summary))))
    .refreshDerivedContext(defaultAvailableEntriesPlus(existsUniquely))
  private val duplicate = createInference("Duplicate", Seq(ElementOf(a, Naturals)), Equals(a, term()))
  private val similar = createInference("Similar", Seq(ElementOf(a, Naturals)), Equals(term(), a))

  private def checkUniquenessInferencesInEntries(entries: ChapterEntry*): Try[Unit] = {
    CheckUniquenessInferencesNotDuplicated(context(defaultEntries ++ entries))
  }
  private val beRejectedAsDuplicate = beLike[Try[Unit]] { case Failure(BadRequestException(message)) =>
    message must beEqualTo("""Cannot have "Duplicate", as it's the same as "Uniqueness of N", which is generated from the term's definition""")
  }

  "checking that uniqueness inferences aren't duplicated" should {
    "allow a term and inferences that differ from its uniqueness" in {
      checkUniquenessInferencesInEntries(existsUniquely, term, similar) must beEqualTo(Success(()))
    }
    "reject an inference that's the same as a term's uniqueness" in {
      checkUniquenessInferencesInEntries(existsUniquely, term, duplicate) must beRejectedAsDuplicate
    }
  }
}
