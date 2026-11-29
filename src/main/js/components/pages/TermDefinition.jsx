import React from "react";
import {createAvailableEntries} from "../AvailableEntriesContext";
import {CopiableExpression} from "../expressions/ExpressionComponent";
import {ExpressionDefinition} from "../ExpressionDefinition";
import {formatHtml} from "../helpers/Formatter";
import Monospace from "../Monospace";
import {ResultWithPremises} from "../ResultWithPremises";
import {TermDefinitionEditor} from "./components/TermDefinitionEditor";
import {useMappedState} from "./utils/entryFunctions";

export function TermDefinition(props) {
  const {definition: definitionJson, justification, ...otherProps} = props;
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
    {justification && <div className="mt-2">
      Justified by <Monospace.Link href={justification.url} style={{textDecoration: justification.isComplete ? undefined : "line-through"}}>{formatHtml(justification.title)}</Monospace.Link>.
    </div>}
  </ExpressionDefinition>;
}
