package net.prover.books.management

import net.prover.entries.GlobalContext
import net.prover.exceptions.BadRequestException
import net.prover.model.AvailableEntries
import net.prover.model.entries.ChapterEntry

import scala.util.{Failure, Success, Try}

/**
  * Checks that every definition in the books that needs justifying (e.g. of a term by a property, or of a property in
  * terms of a related object) is still valid, failing with a `BadRequestException` naming the entry if one isn't. An
  * update could otherwise invalidate a justification by moving, removing or changing something that it depends on, after
  * which the books wouldn't load. The books should already have had their derived context refreshed.
  */
object CheckJustifications {
  def apply(context: GlobalContext): Try[Unit] = {
    context.allEntries.iterator.map { entryWithContext =>
      entryWithContext.entry match {
        case entry: ChapterEntry.HasJustifications =>
          given availableEntries: AvailableEntries = entryWithContext.availableEntries
          entry.validateDefinition.recoverWith { case e =>
            Failure(BadRequestException(s"""Cannot make this change: the definition of "${entry.name}" would be invalid: ${e.getMessage}"""))
          }
        case _ =>
          Success(())
      }
    }.find(_.isFailure).getOrElse(Success(()))
  }
}
