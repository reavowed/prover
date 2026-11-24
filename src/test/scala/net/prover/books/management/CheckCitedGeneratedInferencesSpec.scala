package net.prover.books.management

import net.prover.entries.GlobalContext
import net.prover.exceptions.BadRequestException
import net.prover.model.TestDefinitions.*
import net.prover.model.entries.ChapterEntry
import org.specs2.mutable.Specification

import scala.util.{Failure, Success, Try}

class CheckCitedGeneratedInferencesSpec extends Specification with QualifiedBookFixtures {
  // As in BookStateManager, the new books are refreshed before they're checked
  private def check(oldEntries: Seq[ChapterEntry], newEntries: Seq[ChapterEntry]): Try[Unit] = {
    CheckCitedGeneratedInferences(context(oldEntries), GlobalContext(RefreshDerivedContext(books(newEntries))))
  }

  "checking cited generated inferences" should {
    "allow moving a qualifier after a property when nothing cites the property's qualified versions" in {
      check(defaultEntries, withQualifierAfterCommutative(defaultEntries)) must beLike { case Success(_) => ok }
    }

    "reject moving a qualifier after a property when a proof cites one of the property's qualified versions" in {
      check(defaultEntries :+ citingTheorem, withQualifierAfterCommutative(defaultEntries) :+ citingTheorem) must beLike { case Failure(BadRequestException(message)) =>
        message must beEqualTo("""Cannot make this change: the proof of "Uses Commutative on A" uses "Definition of Commutative on A", which it would remove or change""")
      }
    }

    "reject deleting a qualifier when a proof cites a qualified version generated from it" in {
      check(defaultEntries :+ citingTheorem, without(defaultEntries, BinaryOperationOn) :+ citingTheorem) must beLike { case Failure(BadRequestException(_)) => ok }
    }

    "reject changing a qualifier's definition so that a cited qualified version no longer exists" in {
      // `domain(∘) = A` doesn't fix baseSet(∘), which is what commutativity's definition mentions
      val changedQualifier = BinaryOperationOn.copy(definingStatement = Equals(Domain(f), A))(BinaryOperationOn.equalityDefinition, BinaryOperationOn.qualifierDefinitionTheorem)
      check(defaultEntries :+ citingTheorem, withEntry(defaultEntries, changedQualifier, BinaryOperationOn) :+ citingTheorem) must beLike { case Failure(BadRequestException(_)) => ok }
    }

    "allow deleting a qualifier when nothing cites the inferences generated from it" in {
      check(defaultEntries, without(defaultEntries, BinaryOperationOn)) must beLike { case Success(_) => ok }
    }
  }
}
