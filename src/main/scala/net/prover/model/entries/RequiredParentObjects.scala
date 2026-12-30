package net.prover.model.entries

import com.fasterxml.jackson.annotation.JsonIgnoreProperties
import com.fasterxml.jackson.databind.annotation.JsonSerialize
import net.prover.model._
import net.prover.model.definitions.ExpressionDefinition
import net.prover.model.expressions.{Statement, Term}

/** A related object that a definition is in terms of, and the reason that there's at most one for any parent. */
case class RequiredParentObject(definition: RelatedObjectDefinition, justification: Justification)

/**
  * The related objects of the parent type that a definition is in terms of - e.g. the identity, for invertibility. In the
  * defining statement they're parameters, as if each were bound by a quantifier with the first outermost.
  */
@JsonIgnoreProperties(Array("objects"))
case class RequiredParentObjects(objects: Seq[RequiredParentObject]) {
  @JsonSerialize
  def objectDefinitions: Seq[RelatedObjectDefinition] = objects.map(_.definition)
  def justifications: Seq[Justification] = objects.map(_.justification)

  def referencedEntries: Set[ChapterEntry] = objectDefinitions.flatMap(d => d.referencedEntries + d).toSet

  /** The defining statement, with the given terms as the objects. */
  def specifyDefiningStatement(definingStatement: Statement, objectTerms: Seq[Term]): Statement = {
    objectTerms.reverse.zipWithIndex.foldLeft(definingStatement) { case (statement, (objectTerm, level)) =>
      statement.specify(Seq(objectTerm), 0, level).getOrElse(throw new Exception(s"Could not specify related object in $statement"))
    }
  }

  private def updateJustifications(update: Justification => Justification): RequiredParentObjects = {
    RequiredParentObjects(objects.map(o => o.copy(justification = update(o.justification))))
  }

  /** As [[Justification.updateInferenceSummaries]]. Returns this same object if nothing has changed. */
  def updateJustificationInferenceSummaries(availableEntries: AvailableEntries): RequiredParentObjects = {
    val updated = updateJustifications(_.updateInferenceSummaries(availableEntries))
    if (updated.justifications.zip(justifications).forall { case (newJustification, oldJustification) => newJustification eq oldJustification }) this else updated
  }

  def replaceDefinitions(
    entryReplacements: Map[ChapterEntry, ChapterEntry],
    expressionDefinitionReplacements: Map[ExpressionDefinition, ExpressionDefinition],
    availableEntries: AvailableEntries
  ): RequiredParentObjects = {
    RequiredParentObjects(objects.map { o =>
      RequiredParentObject(
        entryReplacements(o.definition).asInstanceOf[RelatedObjectDefinition],
        o.justification.replaceDefinitions(expressionDefinitionReplacements, availableEntries))
    })
  }

  def serializedLines: Seq[String] = Seq("parentObjects", objectDefinitions.map(_.symbol).mkString(" ").inParens).mkString(" ") +:
    justifications.map(j => s"justification ${j.serialized}")
}

object RequiredParentObjects {
  implicit class OptionOps(option: Option[RequiredParentObjects]) {
    def objectDefinitions: Seq[RelatedObjectDefinition] = option.map(_.objectDefinitions).getOrElse(Nil)
    def addParametersToParsingContext(expressionParsingContext: ExpressionParsingContext): ExpressionParsingContext = {
      option.map(_.objectDefinitions.foldRight(expressionParsingContext) { (d, c) => c.addInitialParameter(d.mainVariableDefinition.name) })
        .getOrElse(expressionParsingContext)
    }
  }
}
