package net.prover.books.management

import net.prover.entries.GlobalContext
import net.prover.exceptions.BadRequestException
import net.prover.model.entries.ChapterEntry
import net.prover.theorems.GetReferencedInferences

import scala.util.{Failure, Success, Try}

/**
  * Checks that an update to the books doesn't remove or change any generated inference (see
  * [[ChapterEntry.generatedInferences]]) that a proof cites, failing with a `BadRequestException` naming the proof
  * and inference if it does. The new books should already have had their derived context refreshed.
  */
object CheckCitedGeneratedInferences {
  /**
    * Checks that every generated inference cited by a proof, before or after the update, still exists where that
    * proof is. Inferences are compared by id, so this allows changes (such as renaming a symbol) that change a
    * generated inference's id as long as the citing proofs are updated to match.
    */
  def apply(oldContext: GlobalContext, newContext: GlobalContext): Try[Unit] = {
    val generatedInferenceIds = (oldContext.allEntries ++ newContext.allEntries).flatMap(_.entry.generatedInferences).map(_.id).toSet
    if (generatedInferenceIds.isEmpty) {
      Success(())
    } else {
      val missing = newContext.allTheorems.iterator.flatMap { theoremWithContext =>
        GetReferencedInferences(theoremWithContext).iterator
          .filter(inference => generatedInferenceIds.contains(inference.id))
          .find(inference => !theoremWithContext.availableEntries.inferencesById.contains(inference.id))
          .map(theoremWithContext -> _)
      }.nextOption()
      missing match {
        case Some((theoremWithContext, inference)) =>
          Failure(BadRequestException(
            s"""Cannot make this change: the proof of "${theoremWithContext.entry.name}" uses "${inference.name}", which it would remove or change"""))
        case None =>
          Success(())
      }
    }
  }
}
