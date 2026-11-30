package net.prover.model.entries

import net.prover.model.*
import net.prover.model.definitions.{Definitions, ExpressionDefinition}
import net.prover.model.expressions.Statement
import net.prover.proving.extraction.{ExtractionCalculator, InferenceExtraction}

import scala.util.{Failure, Success, Try}

/**
  * The reason that a term defined by a property exists and is unique: an inference that concludes `∃!x φ(x)`, where φ(T)
  * is the definition of the term T, either directly or via an extraction.
  */
case class TermJustification(inference: Inference.Summary, extraction: Option[TermJustification.Extraction] = None) {
  /** The statement that justifies the definition. */
  def result: Inference.Summary = extraction.map(_.result).getOrElse(inference)

  /** Every inference that the justification depends on. */
  def referencedInferences: Seq[Inference.Summary] = inference +: extraction.toSeq.flatMap(_.extractionInferences)

  def serialized: String = (inference.id +: extraction.map(_.result.id).toSeq).mkString(" ").inParens

  private def updateInferences(update: Inference.Summary => Inference.Summary): TermJustification = {
    TermJustification(update(inference), extraction.map(e => TermJustification.Extraction(e.result, e.extractionInferences.map(update))))
  }

  /** Updates the stored inferences to match those in `availableEntries`, e.g. if any have been renamed. */
  def updateInferenceSummaries(availableEntries: AvailableEntries): TermJustification = {
    val refreshed = updateInferences(i => availableEntries.inferencesById.get(i.id).map(_.summary).getOrElse(i))
    // Inferences are equal if their ids are, so names have to be compared separately
    if (refreshed.referencedInferences.map(_.name) == referencedInferences.map(_.name)) this else refreshed
  }

  def replaceDefinitions(expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition], availableEntries: AvailableEntries): TermJustification = {
    TermJustification(
      inference.replaceDefinitions(expressionDefinitionReplacements),
      extraction.map(e => TermJustification.Extraction(
        e.result.replaceDefinitions(expressionDefinitionReplacements),
        e.extractionInferences.map(_.replaceDefinitions(expressionDefinitionReplacements))))
    ).updateInferenceSummaries(availableEntries)
  }

  /** Checks that this is a valid justification given the entries before the term. */
  def validate(premises: Seq[Statement], predicate: Statement)(implicit availableEntries: AvailableEntries): Try[Unit] = {
    TermJustification.fromIds(inference.id, extraction.map(_.result.id), premises, predicate).map(_ => ())
  }
}

object TermJustification {
  /**
    * @param result The extraction's own premises and conclusion, whose id is different to that of the inference it was
    *               extracted from.
    * @param extractionInferences The inferences used to extract it.
    */
  case class Extraction(result: Inference.Summary, extractionInferences: Seq[Inference.Summary])
  object Extraction {
    def apply(inferenceExtraction: InferenceExtraction): Extraction = {
      val definition = inferenceExtraction.extractionDefinition
      Extraction(
        inferenceExtraction.derivedSummary,
        definition.extractionInferences ++ definition.reversalInference ++ definition.leftRewrite ++ definition.rightRewrite)
    }
  }

  /** Whether an inference proves the unique existence of a term satisfying `predicate`, for a term with the given premises. */
  def justifies(inference: Inference, premises: Seq[Statement], predicate: Statement)(implicit availableEntries: AvailableEntries): Boolean = {
    availableEntries.uniquenessDefinitionOption.exists(_.unapply(inference.conclusion).exists(_._2 == predicate)) &&
      inference.premises.forall(premises.contains)
  }

  // The uniqueness of the term is stated using equality
  private def checkEqualityExists(implicit availableEntries: AvailableEntries): Try[Unit] = {
    if (availableEntries.equalityDefinitionOption.isDefined)
      Success(())
    else
      Failure(new Exception("Definition by a property is not possible without equality"))
  }

  private def getInference(id: String)(implicit availableEntries: AvailableEntries): Try[Inference] = {
    availableEntries.inferencesById.get(id) match {
      case Some(inference) => Success(inference)
      case None => Failure(new Exception(s"Could not find justification inference with id $id"))
    }
  }

  private def getExtractions(inference: Inference)(implicit availableEntries: AvailableEntries): Seq[Extraction] = {
    implicit val provingContext: ProvingContext = ProvingContext(availableEntries, Definitions(availableEntries))
    ExtractionCalculator.getInferenceExtractions(inference).map(Extraction(_))
  }

  private def mismatch(inference: Inference): Exception = {
    new Exception(s"'${inference.name}' does not justify this definition - it must prove that a unique term with the defined property exists, with no premises other than the definition's")
  }

  /** Finds the justification given by an inference, directly if possible, and otherwise by an extraction of it. */
  def find(inferenceId: String, premises: Seq[Statement], predicate: Statement)(implicit availableEntries: AvailableEntries): Try[TermJustification] = {
    checkEqualityExists.flatMap(_ => getInference(inferenceId)).flatMap { inference =>
      if (justifies(inference, premises, predicate))
        Success(TermJustification(inference.summary))
      else
        getExtractions(inference).find(e => justifies(e.result, premises, predicate)) match {
          case Some(extraction) => Success(TermJustification(inference.summary, Some(extraction)))
          case None => Failure(mismatch(inference))
        }
    }
  }

  /** Gets the justification with exactly the given ids, checking that it's valid. */
  def fromIds(inferenceId: String, extractionId: Option[String], premises: Seq[Statement], predicate: Statement)(implicit availableEntries: AvailableEntries): Try[TermJustification] = {
    for {
      _ <- checkEqualityExists
      inference <- getInference(inferenceId)
      justification <- extractionId match {
        case None =>
          Success(TermJustification(inference.summary))
        case Some(id) =>
          getExtractions(inference).find(_.result.id == id) match {
            case Some(extraction) => Success(TermJustification(inference.summary, Some(extraction)))
            case None => Failure(new Exception(s"Could not find extraction of '${inference.name}' with id $id"))
          }
      }
      _ <- if (justifies(justification.result, premises, predicate)) Success(()) else Failure(mismatch(inference))
    } yield justification
  }
}
