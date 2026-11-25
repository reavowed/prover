package net.prover.model

import net.prover.StepBuilderHelper
import net.prover.entries.EntryParsingContext
import net.prover.model.TestDefinitions.*
import net.prover.model.entries.Theorem
import net.prover.model.proof.Step
import org.specs2.mutable.Specification

class TheoremSpec extends Specification with StepBuilderHelper {

  def createTestTheorem(ignored: Boolean): Theorem = {
    Theorem(
      "Test Theorem",
      getVariableDefinitionsFromStatements(Seq(φ, ψ, χ)),
      Seq(φ, ψ, χ),
      φ,
      Seq(Theorem.Proof(Seq(Step.TargetStep(φ)))),
      ignored)
  }

  def roundTrip(theorem: Theorem): Theorem = {
    given availableEntries: AvailableEntries = defaultAvailableEntries
    given entryParsingContext: EntryParsingContext = summon
    entryParsingContext.proofFileReader.getSerializedProofs(theorem.name) returns theorem.proofs.map(_.serialized)
    val serializedTheorem = theorem.serializedLines.mkString("\n").stripPrefix("theorem ")
    Theorem.parser.parseFromString(serializedTheorem, "Theorem")
  }

  "theorem" should {
    "serialize and parse an ignored theorem" in {
      val theorem = createTestTheorem(ignored = true)
      theorem.serializedLines must contain("ignored")
      roundTrip(theorem).ignored must beTrue
    }

    "serialize and parse a non-ignored theorem" in {
      val theorem = createTestTheorem(ignored = false)
      theorem.serializedLines must not(contain("ignored"))
      roundTrip(theorem).ignored must beFalse
    }

    "be excluded from proving inferences when ignored, but still resolvable by id" in {
      val ignoredTheorem = createTestTheorem(ignored = true)
      val availableEntries = defaultAvailableEntriesPlus(ignoredTheorem)
      availableEntries.allInferences.map(_.id) must not(contain(ignoredTheorem.id))
      availableEntries.inferencesById.keySet must contain(ignoredTheorem.id)
    }

    "be included in proving inferences when not ignored" in {
      val theorem = createTestTheorem(ignored = false)
      defaultAvailableEntriesPlus(theorem).allInferences.map(_.id) must contain(theorem.id)
    }
  }
}
