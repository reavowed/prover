package net.prover.util

import org.specs2.mutable.Specification

import scala.io.Source

class IndefiniteArticleSpec extends Specification {
  // Shared with indefiniteArticle.test.ts
  private val phrasesWithArticles = {
    val source = Source.fromResource("indefiniteArticles.txt")(scala.io.Codec.UTF8)
    try source.getLines().map(_.trim).filter(_.nonEmpty).toList finally source.close()
  }

  "indefinite article" should {
    phrasesWithArticles.foreach { phraseWithArticle =>
      val Array(article, phrase) = phraseWithArticle.split(" ", 2): @unchecked
      s"be '$article' for '$phrase'" in {
        IndefiniteArticle.forPhrase(phrase) must beEqualTo(article)
      }
    }
  }
}
