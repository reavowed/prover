package net.prover.books.management

import net.prover.model.TestDefinitions.*
import org.specs2.mutable.Specification

class RefreshDerivedContextSpec extends Specification with QualifiedBookFixtures {
  "refreshing derived context" should {
    "work out the qualifiers of a newly created property" in {
      val refreshed = RefreshDerivedContext(books(without(defaultEntries, Commutative) :+ staleCommutative))
      qualifiersOfCommutativeIn(refreshed) must beEqualTo(Seq(BinaryOperationOn))
    }

    "give an existing property qualified versions from a qualifier before it" in {
      val refreshed = RefreshDerivedContext(books(withEntry(defaultEntries, staleCommutative, Commutative)))
      qualifiersOfCommutativeIn(refreshed) must beEqualTo(Seq(BinaryOperationOn))
    }

    "remove a property's qualified versions when its qualifier is after it" in {
      val refreshed = RefreshDerivedContext(books(withQualifierAfterCommutative(defaultEntries)))
      qualifiersOfCommutativeIn(refreshed) must beEmpty
    }

    "return the same books if nothing needs refreshing" in {
      val unchanged = books(defaultEntries)
      RefreshDerivedContext(unchanged) must be(unchanged)
    }

    "find a theorem before a qualifier that proves its definition from the qualified type definition" in {
      val refreshed = RefreshDerivedContext(books(withBeforeQualifier(defaultEntries, baseSetOfProductFunction)))
      binaryOperationOnIn(refreshed).qualifierDefinitionTheorem.map(_.name) must beSome("Base Set of Product Function")
    }

    "not use a theorem proving a qualifier's definition if it comes after the qualifier" in {
      val refreshed = RefreshDerivedContext(books(defaultEntries :+ baseSetOfProductFunction))
      binaryOperationOnIn(refreshed).qualifierDefinitionTheorem must beNone
    }

    "keep refreshed entries equal to the originals" in {
      (staleCommutative must beEqualTo(Commutative)) and
        (staleCommutative.hashCode must beEqualTo(Commutative.hashCode)) and
        (BinaryOperationOn.copy()(None, None) must beEqualTo(BinaryOperationOn))
    }
  }
}
