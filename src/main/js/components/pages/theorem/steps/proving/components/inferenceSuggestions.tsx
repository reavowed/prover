import React from "react";
import AvailableEntriesContext from "../../../../../AvailableEntriesContext";
import {Inference} from "../../../../../definitions/EntryDefinitions";
import DisplaySettings, {DisplaySettingsContext} from "../../../../../DisplaySettings";
import {CopiableExpression} from "../../../../../expressions/ExpressionComponent";
import {joinAsList} from "../../../../../helpers/reactFunctions";
import SuggestionDropdownElement from "./SuggestionDropdownElement";

export type InferenceSuggestion = {
  inference: Inference
}

export function getInferenceSuggestionValue({inference}: InferenceSuggestion): string {
  return inference.name;
}

export function renderInferenceSuggestion({inference}: InferenceSuggestion) {
  return <SuggestionDropdownElement
    mainElement={inference.name}
    hoverElement={<AvailableEntriesContext.Consumer>{availableEntries =>
      <DisplaySettingsContext.Provider value={DisplaySettings.forInferenceSummary(inference, availableEntries)}>
        {inference.premises.length > 0 && <>
          {joinAsList(inference.premises.map(p => <CopiableExpression expression={p}/>), false)}
          {" ⊢ "}
        </>}
        <CopiableExpression expression={inference.conclusion}/>
      </DisplaySettingsContext.Provider>
    }</AvailableEntriesContext.Consumer>} />;
}
