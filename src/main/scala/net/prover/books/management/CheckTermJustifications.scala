package net.prover.books.management

import net.prover.entries.GlobalContext
import net.prover.exceptions.BadRequestException
import net.prover.model.AvailableEntries
import net.prover.model.entries.TermDefinitionEntry

import scala.util.{Failure, Success, Try}

/**
  * Checks that every term definition in the books is still valid - in particular, that those defined by a property are
  * still justified by the entries before them - failing with a `BadRequestException` naming the term if one isn't. An
  * update could otherwise invalidate a justification by moving, removing or changing something that it depends on, after
  * which the books wouldn't load. The books should already have had their derived context refreshed.
  */
object CheckTermJustifications {
  def apply(context: GlobalContext): Try[Unit] = {
    context.allEntries.iterator.map { entryWithContext =>
      entryWithContext.entry match {
        case term: TermDefinitionEntry =>
          given availableEntries: AvailableEntries = entryWithContext.availableEntries
          term.definition.validate(term.premises).recoverWith { case e =>
            Failure(BadRequestException(s"""Cannot make this change: the definition of "${term.name}" would be invalid: ${e.getMessage}"""))
          }
        case _ =>
          Success(())
      }
    }.find(_.isFailure).getOrElse(Success(()))
  }
}
