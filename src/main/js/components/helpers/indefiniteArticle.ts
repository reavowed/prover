// Words that start with a vowel but are pronounced as if they start with "y" or "w". Keep in sync with IndefiniteArticle.scala.
const startsWithConsonantSound = /^(unary|uni(?!n|m(?!od)|dent)|use|usu|eu|one\b|once\b)/i;

export function getIndefiniteArticle(phrase: string): "a" | "an" {
  return /^[aeiou]/i.test(phrase) && !startsWithConsonantSound.test(phrase) ? "an" : "a";
}
