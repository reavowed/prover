import _ from "lodash";
import React from "react";
import renderer, {act, ReactTestRenderer} from "react-test-renderer";
import {ReplaceInferencePage} from "../../../main/js/components/pages/ReplaceInferencePage";
import {fetchJson} from "../../../main/js/utils";

jest.mock("../../../main/js/utils", () => ({...jest.requireActual("../../../main/js/utils"), fetchJson: jest.fn()}));
jest.mock("../../../main/js/components/pages/theorem/steps/proving/components/InferenceAutosuggest", () => ({
  __esModule: true,
  default: () => <div className="autosuggest"/>
}));
jest.mock("../../../main/js/components/InferenceSummary", () => ({InferenceSummary: () => null}));
jest.mock("../../../main/js/components/pages/Page", () => ({Page: ({children}: any) => children}));

const mockFetchJson = fetchJson as any;
const createSuggestion = (id: string) => ({inference: {id, name: `Inference ${id}`, premises: [], conclusion: null}});

describe("ReplaceInferencePage", () => {
  let page: ReactTestRenderer;
  const getAutosuggests = () => page.root.findAll(node => !!node.props.fetchSuggestions && !!node.props.setSelectedSuggestion);
  const getSubmitButton = () => _.last(page.root.findAllByType("button"))!; // any alerts' close buttons come first
  const selectInference = (index: number, id: string) => act(() => getAutosuggests()[index].props.setSelectedSuggestion(createSuggestion(id)));
  const submitReplacement = () => act(async () => { getSubmitButton().props.onClick(); });

  beforeEach(() => {
    mockFetchJson.mockReset();
    act(() => {
      page = renderer.create(<ReplaceInferencePage definitions={{}} typeDefinitions={{}} typeRelationDefinitions={{}} standalonePropertyDefinitions={{}} definitionShorthands={{}} displayShorthands={[]}/>);
    });
  });

  it("should only allow submission once two different inferences are selected", () => {
    expect(getSubmitButton().props.disabled).toBe(true);
    selectInference(0, "a");
    expect(getSubmitButton().props.disabled).toBe(true);
    selectInference(1, "a");
    expect(getSubmitButton().props.disabled).toBe(true);
    selectInference(1, "b");
    expect(getSubmitButton().props.disabled).toBe(false);
  });

  it("should clear the selected inference when its text is edited", () => {
    selectInference(0, "a");
    selectInference(1, "b");
    act(() => getAutosuggests()[0].props.onValueChange("Inference"));
    expect(getSubmitButton().props.disabled).toBe(true);
  });

  it("should post the selected inferences", async () => {
    mockFetchJson.mockReturnValue(Promise.resolve(null));
    selectInference(0, "a");
    selectInference(1, "b");
    await submitReplacement();
    expect(mockFetchJson.mock.calls).toEqual([["/replaceInference?old=a&new=b", {method: "POST"}]]);
    expect(JSON.stringify(page.toJSON())).toContain("Replaced ");
  });

  it("should display the error if the replacement fails", async () => {
    mockFetchJson.mockReturnValue(Promise.reject("Could not find extraction"));
    selectInference(0, "a");
    selectInference(1, "b");
    await submitReplacement();
    expect(JSON.stringify(page.toJSON())).toContain("Could not find extraction");
    expect(getSubmitButton().props.disabled).toBe(false);
  });

  const theorem = {...createSuggestion("t"), bookKey: "set-theory", chapterKey: "subsets", theoremKey: "existence-of-ℤ"};
  const typeTheorem = (text: string) => act(() => getAutosuggests()[2].props.onValueChange(text));

  it("should scope the suggestions and the replacement to the selected theorem", async () => {
    mockFetchJson.mockReturnValue(Promise.resolve([]));
    selectInference(0, "a");
    selectInference(1, "b");
    typeTheorem("Inference t");
    act(() => getAutosuggests()[2].props.setSelectedSuggestion(theorem));
    await act(async () => { await getAutosuggests()[1].props.fetchSuggestions("x"); });
    await submitReplacement();
    const theoremUrl = "/replaceInference/set-theory/subsets/existence-of-%E2%84%A4";
    expect(mockFetchJson.mock.calls.map((call: any) => call[0])).toEqual([`${theoremUrl}/suggestNewInferences?searchText=x`, `${theoremUrl}?old=a&new=b`]);
  });

  it("should not replace in all theorems if the theorem text is not a selected theorem", () => {
    selectInference(0, "a");
    selectInference(1, "b");
    typeTheorem("Inference");
    expect(getSubmitButton().props.disabled).toBe(true);
    typeTheorem("");
    expect(getSubmitButton().props.disabled).toBe(false);
  });

  it("should encode the search text when fetching suggestions", async () => {
    mockFetchJson.mockReturnValue(Promise.resolve([]));
    await act(async () => { await getAutosuggests()[0].props.fetchSuggestions("a & b"); });
    expect(mockFetchJson.mock.calls[0][0]).toBe("/replaceInference/suggestOldInferences?searchText=a+%26+b");
  });
});
