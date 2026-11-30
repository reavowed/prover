package net.prover.util

object IndefiniteArticle {
  // Words that start with a vowel but are pronounced as if they start with "y" or "w". Keep in sync with indefiniteArticle.ts.
  private val startsWithConsonantSound = "(?i)^(unary|uni(?!n|m(?!od)|dent)|use|usu|eu|one\\b|once\\b)".r
  private val startsWithVowel = "(?i)^[aeiou]".r

  def forPhrase(phrase: String): String = {
    if (startsWithVowel.findFirstIn(phrase).nonEmpty && startsWithConsonantSound.findFirstIn(phrase).isEmpty) "an" else "a"
  }
}
