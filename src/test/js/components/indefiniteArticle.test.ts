import {readFileSync} from "fs";
import {join} from "path";
import {getIndefiniteArticle} from "../../../main/js/components/helpers/indefiniteArticle";

// Shared with IndefiniteArticleSpec.scala
const phrasesWithArticles = readFileSync(join(__dirname, "../../resources/indefiniteArticles.txt"), "utf8")
  .split(/\r?\n/)
  .filter(line => line.length)
  .map(line => [line.slice(0, line.indexOf(" ")), line.slice(line.indexOf(" ") + 1)]);

test.each(phrasesWithArticles)("indefinite article should be '%s' for '%s'", (article, phrase) => {
  expect(getIndefiniteArticle(phrase)).toBe(article);
});
