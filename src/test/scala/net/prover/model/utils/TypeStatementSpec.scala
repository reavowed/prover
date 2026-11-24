package net.prover.model.utils

import net.prover.model.TestDefinitions.*
import net.prover.model.entries.{ParentTypeConditions, PropertyDefinitionOnType}
import net.prover.model.expressions.Term
import net.prover.model.{AvailableEntries, TermVariablePlaceholder}
import org.specs2.mutable.Specification

class TypeStatementSpec extends Specification {
  private val f = TermVariablePlaceholder("f", 0)
  private val A = TermVariablePlaceholder("A", 1)
  private val B = TermVariablePlaceholder("B", 2)
  private val C = TermVariablePlaceholder("C", 3)

  // A property that requires its parent's qualifier, and so is applied to the qualifier's terms
  private val Surjective = PropertyDefinitionOnType(
    "surjective",
    ParentTypeConditions(Function, Some(FunctionFrom), None, None, ConjunctionDefinition),
    None,
    Equals(Range(f), B))(Nil)

  "a type statement" should {
    given AvailableEntries = defaultAvailableEntries

    "include a property without qualifier terms on a qualified type" in {
      val binaryOperationOnA = Conjunction(BinaryOperation(f), BinaryOperationOn(f, A))
      val statement = Conjunction(binaryOperationOnA, Commutative(f))
      val typeStatement = ExpressionUtils.getTypeStatement(statement)
      (typeStatement.map(_.explicitQualifier) must beSome(Some(BinaryOperationOn))) and
        (typeStatement.map(_.qualifierTerms) must beSome(Seq[Term](A))) and
        (typeStatement.map(_.properties.map(_.propertyDefinitionOnType)) must beSome(Seq(Commutative))) and
        (typeStatement.map(_.typeAndQualifierStatement) must beSome(binaryOperationOnA)) and
        (typeStatement.map(_.baseStatement) must beSome(statement))
    }

    "not include a property before the qualifier" in {
      ExpressionUtils.getTypeStatement(Conjunction(Conjunction(BinaryOperation(f), Commutative(f)), BinaryOperationOn(f, A))) must beNone
    }
  }

  "a type statement with a property that requires the qualifier" should {
    given AvailableEntries = defaultAvailableEntriesPlus(Surjective)
    val functionFromAToB = Conjunction(Function(f), FunctionFrom(f, A, B))

    "include the property if it's applied to the qualifier's terms" in {
      ExpressionUtils.getTypeStatement(Conjunction(functionFromAToB, Surjective(f, A, B))).map(_.properties.map(_.propertyDefinitionOnType)) must beSome(Seq(Surjective))
    }

    "not include the property if it's applied to other terms" in {
      ExpressionUtils.getTypeStatement(Conjunction(functionFromAToB, Surjective(f, A, C))) must beNone
    }
  }
}
