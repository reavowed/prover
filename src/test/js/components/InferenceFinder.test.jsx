import React from "react";
import ReactDOM from "react-dom";
import {act} from "react-dom/test-utils";
import AvailableEntriesContext, {createAvailableEntries} from "../../../main/js/components/AvailableEntriesContext";
import DisplaySettings, {DisplaySettingsContext} from "../../../main/js/components/DisplaySettings";
import BoundVariableListContext from "../../../main/js/components/expressions/boundVariables/BoundVariableListContext";
import {InferenceFinder} from "../../../main/js/components/pages/theorem/steps/proving/components/InferenceFinder";
import {Variable} from "../../../main/js/models/Expression";

let mockSelectInference;
jest.mock("../../../main/js/components/pages/theorem/steps/proving/components/InferenceAutosuggest", () => ({
  __esModule: true,
  default: ({setSelectedSuggestion}) => {
    mockSelectInference = setSelectedSuggestion;
    return null;
  }
}));

const availableEntries = createAvailableEntries({
  definitions: {},
  typeDefinitions: {},
  typeRelationDefinitions: {},
  standalonePropertyDefinitions: {},
  definitionShorthands: {},
  displayShorthands: []
});

function createVariableDefinitions(statementNames) {
  return {statements: statementNames.map(name => ({name, arity: 0, attributes: []})), terms: []};
}

function createConclusion(variableName, variableDefinitions) {
  return {
    conclusion: new Variable(variableName, []),
    variableDefinitions,
    additionalVariableNames: [],
    extractionDefinition: {extractionInferenceIds: []},
    premises: [],
    substitutions: {statements: variableDefinitions.statements.map(() => null), terms: []}
  };
}

function createTarget(possibleConclusions) {
  return {target: new Variable("s0", []), additionalBoundVariables: [], wrappingDefinitions: [], possibleConclusions};
}

function createPossibleInference(name, statementNames, conclusionVariableNames, numberOfTargets = 1) {
  const variableDefinitions = createVariableDefinitions(statementNames);
  const conclusions = conclusionVariableNames.map(variableName => createConclusion(variableName, variableDefinitions));
  return {
    inference: {name, variableDefinitions, conclusion: conclusions[0].conclusion},
    possibleTargets: Array.from({length: numberOfTargets}, () => createTarget(conclusions))
  };
}

const inferenceWithFourVariables = createPossibleInference("Four Variables", ["A", "B", "C", "FourthVariable"], ["s3"]);
const inferenceWithThreeVariables = createPossibleInference("Three Variables", ["A", "B", "ThirdVariable"], ["s2"]);

describe("InferenceFinder", () => {
  let container, pendingPremiseFetches, unhandledRejections;
  const recordUnhandledRejection = error => unhandledRejections.push(error);

  beforeEach(() => {
    React.Component.prototype.setStatePromise = function(newState) {
      return new Promise(resolve => this.setState(newState, resolve));
    };
    window.HTMLElement.prototype.scrollIntoView = () => {};
    pendingPremiseFetches = [];
    unhandledRejections = [];
    process.on("unhandledRejection", recordUnhandledRejection);
    container = document.createElement("div");
    document.body.appendChild(container);
    const fetchPossiblePremises = (inference, wrappingDefinitions, extractionDefinition) =>
      new Promise(resolve => pendingPremiseFetches.push({inference, extractionDefinition, resolve}));
    act(() => {
      ReactDOM.render(
        <AvailableEntriesContext.Provider value={availableEntries}>
          <DisplaySettingsContext.Provider value={new DisplaySettings(createVariableDefinitions(["P"]), {})}>
            <BoundVariableListContext.Provider value={[]}>
              <InferenceFinder title="Select Inference" fetchPossiblePremises={fetchPossiblePremises} submit={() => Promise.resolve()}/>
            </BoundVariableListContext.Provider>
          </DisplaySettingsContext.Provider>
        </AvailableEntriesContext.Provider>,
        container);
    });
  });

  afterEach(() => {
    ReactDOM.unmountComponentAtNode(container);
    container.remove();
    process.removeListener("unhandledRejection", recordUnhandledRejection);
    delete React.Component.prototype.setStatePromise;
    delete window.HTMLElement.prototype.scrollIntoView;
  });

  const waitForPendingPromises = () => new Promise(resolve => setTimeout(resolve, 0));

  async function selectInference(possibleInference) {
    await act(async () => {
      mockSelectInference(possibleInference);
      await waitForPendingPromises();
    });
  }

  async function resolvePremiseFetch(fetchIndex, conclusion) {
    await act(async () => {
      pendingPremiseFetches[fetchIndex].resolve({...conclusion, possiblePremises: []});
      await waitForPendingPromises();
    });
  }

  async function selectOption(select, value) {
    await act(async () => {
      select.value = value;
      select.dispatchEvent(new window.Event("change", {bubbles: true}));
      await waitForPendingPromises();
    });
  }

  const getOnlyConclusion = possibleInference => possibleInference.possibleTargets[0].possibleConclusions[0];

  it("can change to an inference with fewer variables", async () => {
    await selectInference(inferenceWithFourVariables);
    await resolvePremiseFetch(0, getOnlyConclusion(inferenceWithFourVariables));
    expect(container.textContent).toContain("FourthVariable");

    await selectInference(inferenceWithThreeVariables);
    expect(container.textContent).not.toContain("FourthVariable");
    await resolvePremiseFetch(1, getOnlyConclusion(inferenceWithThreeVariables));

    expect(pendingPremiseFetches.map(f => f.inference.name)).toEqual(["Four Variables", "Three Variables"]);
    expect(container.textContent).toContain("ThirdVariable");
    expect(unhandledRejections).toEqual([]);
  });

  it("ignores premises for a previous inference that arrive after those for the current one", async () => {
    await selectInference(inferenceWithFourVariables);
    await selectInference(inferenceWithThreeVariables);
    expect(pendingPremiseFetches.map(f => f.inference.name)).toEqual(["Four Variables", "Three Variables"]);

    await resolvePremiseFetch(1, getOnlyConclusion(inferenceWithThreeVariables));
    await resolvePremiseFetch(0, getOnlyConclusion(inferenceWithFourVariables));

    expect(container.textContent).toContain("ThirdVariable");
    expect(container.textContent).not.toContain("FourthVariable");
    expect(unhandledRejections).toEqual([]);
  });

  it("clears the previous target when changing to an inference with several possible targets", async () => {
    const inferenceWithTwoTargets = createPossibleInference("Two Targets", ["A", "B", "ThirdVariable"], ["s2"], 2);
    await selectInference(inferenceWithFourVariables);
    await resolvePremiseFetch(0, getOnlyConclusion(inferenceWithFourVariables));

    await selectInference(inferenceWithTwoTargets);

    expect(container.textContent).toContain("Choose target");
    expect(container.textContent).not.toContain("Save Changes");
    expect(pendingPremiseFetches).toHaveLength(1);
    expect(unhandledRejections).toEqual([]);
  });

  it("ignores premises for a previously chosen conclusion of the same inference", async () => {
    const inferenceWithTwoConclusions = createPossibleInference("Two Conclusions", ["FirstVariable", "SecondVariable"], ["s0", "s1"]);
    const {possibleConclusions} = inferenceWithTwoConclusions.possibleTargets[0];
    const conclusionsWithDistinctExtractions = possibleConclusions.map((c, i) => ({...c, extractionDefinition: {extractionInferenceIds: [`extraction ${i}`]}}));
    await selectInference({...inferenceWithTwoConclusions, possibleTargets: [createTarget(conclusionsWithDistinctExtractions)]});
    await selectOption(container.querySelector("select"), "1");
    expect(pendingPremiseFetches.map(f => f.extractionDefinition.extractionInferenceIds)).toEqual([["extraction 0"], ["extraction 1"]]);

    await resolvePremiseFetch(1, conclusionsWithDistinctExtractions[1]);
    const textAfterLatestResponse = container.textContent;
    expect(textAfterLatestResponse).toContain("Substitutions");
    await resolvePremiseFetch(0, conclusionsWithDistinctExtractions[0]);

    expect(container.textContent).toEqual(textAfterLatestResponse);
    expect(unhandledRejections).toEqual([]);
  });
});
