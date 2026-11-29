import _ from "lodash";
import path from "path";
import React, {useContext} from "react";
import InputWithShorthandReplacement from "../../helpers/InputWithShorthandReplacement";
import ObjectInputWithSimpleForm from "../../helpers/ObjectInputWithSimpleForm";
import SimpleSelectControl from "../../helpers/SimpleSelectControl";
import ChapterContext from "./ChapterContext";

const equality = "Equality";
const property = "Property";
const isEquality = term => term.definitionType === equality;
const isProperty = term => term.definitionType === property;

const values = [
  {key: "symbol", title: "Symbol"},
  {key: "disambiguator", title: "Disambiguator"},
  {key: "components", title: "Components"},
  {key: "name", title: "Name"},
  {key: "format", title: "Format (in parens)"},
  {key: "premises", title: "Premises", inputType: InputWithShorthandReplacement, inputProps: {as: "textarea"}},
  {key: "definitionType", title: "Definition Type", initialValue: equality, inputType: SimpleSelectControl, inputProps: {options: [equality, property]}},
  {key: "value", title: "Equal to", inputType: InputWithShorthandReplacement, showIf: isEquality},
  {key: "predicate", title: "Definition ('_' as placeholder)", inputType: InputWithShorthandReplacement, showIf: isProperty},
  {key: "justification", title: "Justification Inference ID", showIf: isProperty},
  {key: "shorthand", title: "Shorthand"},
  {key: "attributes", title: "Attributes"},
];

export default function TermDefinitionInput({onCancel}) {
  const context = useContext(ChapterContext);
  function saveTerm(termToAdd) {
    const {definitionType, value, predicate, justification, ...otherProperties} = termToAdd;
    const body = {
      ...otherProperties,
      premises: _.filter(termToAdd.premises.split(/\r?\n/), s => s.length),
      definition: definitionType === equality ? {type: "equality", value} : {type: "property", predicate, justification}
    };
    return context.updateChapter(path.join(context.url, "termDefinitions"), {method: "POST", body});
  }
  return <ObjectInputWithSimpleForm description="Term Definition" values={values} save={saveTerm} onCancel={onCancel} />;
}
