package net.prover.books.management

import net.prover.model.TestDefinitions.*
import org.specs2.mutable.Specification

class BookStateManagerSpec extends Specification with QualifiedBookFixtures {
  "checking whether an update only changed theorems" should {
    "be true when only a theorem was added" in {
      BookStateManager.onlyTheoremsChanged(books(defaultEntries), books(defaultEntries :+ citingTheorem)) must beTrue
    }

    "be false when another entry was replaced, even by an equal one" in {
      BookStateManager.onlyTheoremsChanged(books(defaultEntries), books(withEntry(defaultEntries, staleCommutative, Commutative))) must beFalse
    }

    "be false when entries were reordered" in {
      BookStateManager.onlyTheoremsChanged(books(defaultEntries), books(withQualifierAfterCommutative(defaultEntries))) must beFalse
    }
  }
}
