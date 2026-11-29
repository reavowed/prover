package net.prover.controllers

import jakarta.servlet.http.HttpServletRequest
import net.prover.model.*
import net.prover.model.expressions.DefinedStatement
import net.prover.model.proof.Step
import net.prover.theorems.GetReferencedInferences
import net.prover.theorems.steps.FindStepsOfType
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.web.bind.annotation.{GetMapping, RequestMapping, RequestParam, RestController}

import java.util.regex.Pattern

@RestController
@RequestMapping(Array("/stats"))
class StatsController @Autowired() (val bookService: BookService) {

  @GetMapping(value = Array("longestProofs"))
  def getLongestProofs(
    request: HttpServletRequest
  ): Seq[(String, Int)] = {
    val urlsWithLengths = for {
      bookWithContext <- bookService.globalContext.booksWithContexts
      chapterWithContext <- bookWithContext.chaptersWithContexts
      theoremWithContext <- chapterWithContext.theoremsWithContexts
    } yield ("http://" + request.getHeader("Host") + BookService.getEntryUrl(theoremWithContext), theoremWithContext.theorem.proofs.map(_.steps.map(_.length).sum).min)
    urlsWithLengths
        .sortBy { case (_, length) => -1 * length }
        .take(10)
  }

  @GetMapping(value = Array("unusedInferences"))
  def getUnusedInferences(
    request: HttpServletRequest
  ): Seq[String] = {
    val usedInferences = bookService.globalContext.allEntries.flatMap(GetReferencedInferences(_)).toSet
    for {
      bookWithContext <- bookService.globalContext.booksWithContexts
      chapterWithContext <- bookWithContext.chaptersWithContexts
      inferenceWithContext <- chapterWithContext.theoremsWithContexts
      if !usedInferences.contains(inferenceWithContext.entry)
    } yield "http://" + request.getHeader("Host") + BookService.getEntryUrl(inferenceWithContext)
  }

  @GetMapping(value = Array("unprovenTheorems"))
  def getUnprovenTheorems(request: HttpServletRequest): Seq[String] = {
    val globalContext = bookService.globalContext
    for {
      bookWithContext <- bookService.globalContext.booksWithContexts
      chapterWithContext <- bookWithContext.chaptersWithContexts
      theoremWithContext <- chapterWithContext.theoremsWithContexts
      if !theoremWithContext.theorem.isComplete(theoremWithContext)
    } yield "http://" + request.getHeader("Host") + BookService.getEntryUrl(theoremWithContext)
  }

  @GetMapping(value = Array("findAssertions"))
  def findAssertions(
    request: HttpServletRequest,
    @RequestParam inferenceId: String,
    @RequestParam(required = false) statementSymbol: String
  ): Seq[(String, String)] = {
    for {
      bookWithContext <- bookService.globalContext.booksWithContexts
      chapterWithContext <- bookWithContext.chaptersWithContexts
      theoremWithContext <- chapterWithContext.theoremsWithContexts
      assertionWithContext <- FindStepsOfType[Step.AssertionStep](theoremWithContext)
      assertion = assertionWithContext.step
      if assertion.inference.id == inferenceId
      if Option(statementSymbol).forall(symbol =>
        assertion.statement.asOptionalInstanceOf[DefinedStatement]
          .exists(_.definition.symbol == symbol))
    } yield ("http://" + request.getHeader("Host") + BookService.getEntryUrl(theoremWithContext), assertionWithContext.stepContext.stepReference.stepPath.mkString("."))
  }

  @GetMapping(value = Array("findElisions"))
  def findElisions(
    request: HttpServletRequest,
    @RequestParam inferenceId: String
  ): Seq[(String, String)] = {
    for {
      bookWithContext <- bookService.globalContext.booksWithContexts
      chapterWithContext <- bookWithContext.chaptersWithContexts
      theoremWithContext <- chapterWithContext.theoremsWithContexts
      stepWithContext <- FindStepsOfType[Step.ElidedStep](theoremWithContext)
      if stepWithContext.step.highlightedInference.exists(_.id == inferenceId)
    } yield ("http://" + request.getHeader("Host") + BookService.getEntryUrl(theoremWithContext), stepWithContext.stepContext.stepReference.stepPath.mkString("."))
  }

  @GetMapping(value = Array("nonAlphanumericTheorems"))
  def findNonAlphanumericTheorems(
    request: HttpServletRequest
  ): Seq[String] = {
    for {
      bookWithContext <- bookService.globalContext.booksWithContexts
      chapterWithContext <- bookWithContext.chaptersWithContexts
      theoremWithContext <- chapterWithContext.theoremsWithContexts
      if Pattern.compile("[^A-Za-z0-9-'()]").matcher(theoremWithContext.entryKey).find()
    } yield "http://" + request.getHeader("Host") + BookService.getEntryUrl(theoremWithContext)
  }
}
