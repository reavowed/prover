package net.prover.model.entries

import net.prover.model.*
import net.prover.model.definitions.{Definitions, ExpressionDefinition}
import net.prover.proving.extraction.{ExtractionCalculator, InferenceExtraction}

import scala.util.{Failure, Success, Try}

/**
  * The reason that a definition is valid: an inference that meets some requirement (see [[JustificationRequirement]]),
  * either directly or via an extraction.
  */
case class Justification(inference: Inference.Summary, extraction: Option[Justification.Extraction] = None) {
  /** The statement that justifies the definition. */
  def result: Inference.Summary = extraction.map(_.result).getOrElse(inference)

  /** Every inference that the justification depends on. */
  def referencedInferences: Seq[Inference.Summary] = inference +: extraction.toSeq.flatMap(_.extractionInferences)

  def serialized: String = (inference.id +: extraction.map(_.result.id).toSeq).mkString(" ").inParens

  private def updateInferences(update: Inference.Summary => Inference.Summary): Justification = {
    Justification(update(inference), extraction.map(e => Justification.Extraction(e.result, e.extractionInferences.map(update))))
  }

  /** Updates the stored inferences to match those in `availableEntries`, e.g. if any have been renamed. */
  def updateInferenceSummaries(availableEntries: AvailableEntries): Justification = {
    val refreshed = updateInferences(i => availableEntries.inferencesById.get(i.id).map(_.summary).getOrElse(i))
    // Inferences are equal if their ids are, so names have to be compared separately
    if (refreshed.referencedInferences.map(_.name) == referencedInferences.map(_.name)) this else refreshed
  }

  def replaceDefinitions(expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition], availableEntries: AvailableEntries): Justification = {
    Justification(
      inference.replaceDefinitions(expressionDefinitionReplacements),
      extraction.map(e => Justification.Extraction(
        e.result.replaceDefinitions(expressionDefinitionReplacements),
        e.extractionInferences.map(_.replaceDefinitions(expressionDefinitionReplacements))))
    ).updateInferenceSummaries(availableEntries)
  }

  /** Checks that this still meets the requirement, given the entries before the definition. */
  def validate(requirement: JustificationRequirement)(implicit availableEntries: AvailableEntries): Try[Unit] = {
    Justification.fromIds(inference.id, extraction.map(_.result.id), requirement).map(_ => ())
  }
}

object Justification {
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

  private def mismatch(inference: Inference, requirement: JustificationRequirement): Exception = {
    new Exception(s"'${inference.name}' does not justify this definition - it must prove that ${requirement.description}")
  }

  /** Finds the justification given by an inference, directly if possible, and otherwise by an extraction of it. */
  def find(inferenceId: String, requirement: JustificationRequirement)(implicit availableEntries: AvailableEntries): Try[Justification] = {
    requirement.checkCanBeMet.flatMap(_ => getInference(inferenceId)).flatMap { inference =>
      if (requirement.isMetBy(inference))
        Success(Justification(inference.summary))
      else
        getExtractions(inference).find(e => requirement.isMetBy(e.result)) match {
          case Some(extraction) => Success(Justification(inference.summary, Some(extraction)))
          case None => Failure(mismatch(inference, requirement))
        }
    }
  }

  /** Gets the justification with exactly the given ids, checking that it's valid. */
  def fromIds(inferenceId: String, extractionId: Option[String], requirement: JustificationRequirement)(implicit availableEntries: AvailableEntries): Try[Justification] = {
    for {
      _ <- requirement.checkCanBeMet
      inference <- getInference(inferenceId)
      justification <- extractionId match {
        case None =>
          Success(Justification(inference.summary))
        case Some(id) =>
          getExtractions(inference).find(_.result.id == id) match {
            case Some(extraction) => Success(Justification(inference.summary, Some(extraction)))
            case None => Failure(new Exception(s"Could not find extraction of '${inference.name}' with id $id"))
          }
      }
      _ <- if (requirement.isMetBy(justification.result)) Success(()) else Failure(mismatch(inference, requirement))
    } yield justification
  }

  /** Gets the justification from its serialized form: the id of an inference, and optionally that of an extraction of it. */
  def fromSerializedIds(ids: Seq[String], requirement: JustificationRequirement)(implicit availableEntries: AvailableEntries): Try[Justification] = {
    ids match {
      case inferenceId +: extractionIds if extractionIds.length <= 1 =>
        fromIds(inferenceId, extractionIds.headOption, requirement)
      case _ =>
        Failure(new Exception("a justification must be an inference id and optionally an extraction id"))
    }
  }
}
