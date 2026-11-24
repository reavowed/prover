package net.prover.controllers

import net.prover.exceptions.{BadRequestException, NotFoundException}
import org.springframework.http.{HttpStatus, ResponseEntity}
import org.springframework.web.bind.annotation.{ExceptionHandler, RestControllerAdvice}

/**
  * Turns request exceptions that are thrown, rather than returned as a failed `Try` (which `toResponseEntity` already
  * handles), into the same responses - e.g. a book update rejected by [[net.prover.books.management.CheckCitedGeneratedInferences]].
  */
@RestControllerAdvice
class RequestExceptionHandler {
  @ExceptionHandler(Array(classOf[BadRequestException]))
  def handleBadRequest(e: BadRequestException): ResponseEntity[String] = new ResponseEntity(e.message, HttpStatus.BAD_REQUEST)

  @ExceptionHandler(Array(classOf[NotFoundException]))
  def handleNotFound(e: NotFoundException): ResponseEntity[String] = new ResponseEntity(s"${e.objectDescription} not found", HttpStatus.NOT_FOUND)
}
