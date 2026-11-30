package net.prover.exceptions

case class MissingAttributeException(attribute: String) extends Exception(s"There is no definition with the '$attribute' attribute")
