import React from "react";
import {createAvailableEntries} from "../AvailableEntriesContext";
import {CopiableExpression} from "../expressions/ExpressionComponent";
import {ExpressionDefinition} from "../ExpressionDefinition";
import {ResultWithPremises} from "../ResultWithPremises";
import Justifications from "./components/Justifications";
import {TermDefinitionEditor} from "./components/TermDefinitionEditor";
import {useMappedState} from "./utils/entryFunctions";

export function TermDefinition(props) {
  const {definition: definitionJson, justifications, ...otherProps} = props;
  const availableEntries = createAvailableEntries(props);
  const [definition, setDefinition] = useMappedState(definitionJson, availableEntries.parser.parseTermDefinition);

  const result = definition.value ?
    <><CopiableExpression expression={definition.defaultValue}/> is defined to be <CopiableExpression expression={definition.value}/></> :
    <><CopiableExpression expression={definition.defaultValue}/> is defined such that <CopiableExpression expression={definition.definingStatement} splitConjunction /></>;

  return <ExpressionDefinition title="Term Definition" definition={definition} setDefinition={setDefinition} availableEntries={availableEntries} hasDisambiguator
                               definitionEditor={<TermDefinitionEditor url={props.url} definition={definition}/>}
                               {...otherProps}>
    <ResultWithPremises premises={definition.premises}
                        result={result}/>
    <Justifications justifications={justifications} />
  </ExpressionDefinition>;
}
