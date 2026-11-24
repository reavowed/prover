package net.prover.books.management

import net.prover.model.TestDefinitions.*
import org.specs2.mutable.Specification

class BookStateManagerSpec extends Specification with QualifiedBookFixtures {
  "checking whether an update only changed theorems" should {
    "be true when only a theorem's proof changed" in {
      val reprovedTheorem = citingTheorem.copy(proofs = Nil)
      BookStateManager.onlyTheoremsChanged(books(defaultEntries :+ citingTheorem), books(defaultEntries :+ reprovedTheorem)) must beTrue
    }

    "be false when a theorem was added, as theorems can affect generated inferences" in {
      BookStateManager.onlyTheoremsChanged(books(defaultEntries), books(defaultEntries :+ citingTheorem)) must beFalse
    }

    "be false when another entry was replaced, even by an equal one" in {
      BookStateManager.onlyTheoremsChanged(books(defaultEntries), books(withEntry(defaultEntries, staleCommutative, Commutative))) must beFalse
    }

    "be false when entries were reordered" in {
      BookStateManager.onlyTheoremsChanged(books(defaultEntries), books(withQualifierAfterCommutative(defaultEntries))) must beFalse
    }
  }
}
