import React from "react";
import renderer, {act, ReactTestInstance} from "react-test-renderer";
import AvailableEntriesContext from "../../../main/js/components/AvailableEntriesContext";
import {ClickableText} from "../../../main/js/components/pages/theorem/steps/components/ClickableText";
import {GeneralizationStep} from "../../../main/js/components/pages/theorem/steps/GeneralizationStep";
import ProofContext from "../../../main/js/components/pages/theorem/ProofContext";
import {GeneralizationStep as GeneralizationStepModel} from "../../../main/js/models/Step";
import {treeToString} from "../models/ExpressionComponent.helpers";

// Replace the layout / drag-and-drop wrappers with pass-throughs, so the step can be rendered in isolation
jest.mock("../../../main/js/components/pages/theorem/steps/Step", () => {
  const passThrough = ({children}: any) => children;
  return {__esModule: true, default: {WithSubsteps: passThrough, WithoutSubsteps: passThrough, Antecedent: passThrough}};
});
jest.mock("../../../main/js/components/pages/theorem/steps/components/ProofLine", () => {
  const ProofLine: any = ({children}: any) => children;
  ProofLine.SingleStatementWithPrefix = () => null;
  return {__esModule: true, default: ProofLine};
});
jest.mock("../../../main/js/components/pages/theorem/steps/Steps", () => {
  return {__esModule: true, default: {Children: () => null}};
});

const generalizationDefinition = {symbol: "∀", baseFormatString: "(∀%1)%2"} as any;

function renderStep(fetchJsonForStepAndReplace: jest.Mock) {
  const step = new GeneralizationStepModel(1, "x", [], generalizationDefinition, [0]);
  const proofContext = {
    fetchJsonForStepAndReplace,
    getHighlighting: () => [[], []]
  } as any;
  let testRenderer: renderer.ReactTestRenderer;
  act(() => {
    testRenderer = renderer.create(
      <AvailableEntriesContext.Provider value={{displayShorthands: [], disambiguatorAdders: []} as any}>
        <ProofContext.Provider value={proofContext}>
          <GeneralizationStep step={step} showConclusion={false} />
        </ProofContext.Provider>
      </AvailableEntriesContext.Provider>,
      // InlineTextEditor measures and focuses its input, so it needs a real DOM node
      {createNodeMock: () => document.createElement("input")}
    );
  });
  return testRenderer!;
}

describe("GeneralizationStep", () => {
  it("displays the variable name as clickable text", () => {
    const testRenderer = renderStep(jest.fn());
    const clickable = testRenderer.root.findByType(ClickableText);
    expect(treeToString(clickable)).toEqual("x");
  });

  it("renames the bound variable via the step's boundVariable endpoint", async () => {
    const fetchJsonForStepAndReplace = jest.fn(() => Promise.resolve());
    const testRenderer = renderStep(fetchJsonForStepAndReplace);

    act(() => { testRenderer.root.findByType(ClickableText).props.onFocus(); });
    const input: ReactTestInstance = testRenderer.root.findByType("input");
    act(() => { input.props.onChange({target: {value: "y"}}); });
    await act(async () => {
      testRenderer.root.findByType("input").props.onKeyUp({key: "Enter", preventDefault() {}, stopPropagation() {}});
    });

    expect(fetchJsonForStepAndReplace).toHaveBeenCalledWith([0], "boundVariable", {method: "PUT", body: "y"});
  });
});
