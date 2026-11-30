package net.prover.controllers.models

import net.prover.model.Inference

case class InferenceSuggestion(inference: Inference.Summary)
case class TheoremSuggestion(inference: Inference.Summary, bookKey: String, chapterKey: String, theoremKey: String)
