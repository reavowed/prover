package net.prover.books.management

import net.prover.entries.GlobalContext
import net.prover.exceptions.BadRequestException
import net.prover.model.*
import net.prover.model.entries.{ChapterEntry, TermDefinitionEntry}

import scala.util.{Failure, Success, Try}

/**
  * Checks that no entry states the same thing as the generated uniqueness of a term, failing with a
  * `BadRequestException` naming both if one does. Inferences are looked up by id, so citations of the two couldn't be
  * told apart.
  */
object CheckUniquenessInferencesNotDuplicated {
  def apply(context: GlobalContext): Try[Unit] = {
    val entries = context.allEntries.map(_.entry)
    val uniquenessInferences = getUniquenessInferences(entries)
    entries.iterator.map(checkEntry(_)(uniquenessInferences)).find(_.isFailure).getOrElse(Success(()))
  }

  private def getUniquenessInferences(entries: Seq[ChapterEntry]): Map[String, (ChapterEntry, Inference)] = {
    (for {
      term <- entries.ofType[TermDefinitionEntry]
      inference <- term.allUniquenessInferences
    } yield inference.id -> (term, inference)).toMap
  }

  private def checkEntry(entry: ChapterEntry)(uniquenessInferences: Map[String, (ChapterEntry, Inference)]): Try[Unit] = {
    entry.inferences.iterator.flatMap(inference => uniquenessInferences.get(inference.id)).find { case (term, _) => !(term eq entry) } match {
      case Some((_, uniquenessInference)) =>
        Failure(BadRequestException(s"""Cannot have "${entry.name}", as it's the same as "${uniquenessInference.name}", which is generated from the term's definition"""))
      case None =>
        Success(())
    }
  }
}
