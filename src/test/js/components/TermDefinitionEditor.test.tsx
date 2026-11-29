import React from "react";
import renderer, {act, ReactTestRenderer} from "react-test-renderer";
import {DisplaySettingsContext} from "../../../main/js/components/DisplaySettings";
import {TermDefinitionEditor} from "../../../main/js/components/pages/components/TermDefinitionEditor";
import {DefinedExpression} from "../../../main/js/models/Expression";
import {Parser} from "../../../main/js/Parser";
import {fetchJson} from "../../../main/js/utils";

jest.mock("../../../main/js/utils", () => ({...jest.requireActual("../../../main/js/utils"), fetchJson: jest.fn()}));
// Replace the inputs with plain ones, so that the editor can be rendered in isolation
jest.mock("../../../main/js/components/helpers/InputWithShorthandReplacement", () => ({
  __esModule: true,
  default: (props: any) => <input {...props} className="definition"/>
}));
jest.mock("../../../main/js/components/pages/components/EditableProperty", () => ({
  __esModule: true,
  default: (props: any) => <input {...props} className="value"/>
}));

const definitions: any = {
  "=": {symbol: {baseSymbol: "=", disambiguator: null, serialized: "=", forDisplay: "="}, baseFormatString: "%1 = %2", numberOfBoundVariables: 0, components: [{type: "term", name: "a", arity: 0}, {type: "term", name: "b", arity: 0}], attributes: ["equality"]},
  "∅": {symbol: {baseSymbol: "∅", disambiguator: null, serialized: "∅", forDisplay: "∅"}, baseFormatString: "∅", numberOfBoundVariables: 0, components: [], attributes: []}
};
const parser = new Parser(definitions, {}, {}, {});

function parseTermDefinitionWithValueAndJustification(value: any, justificationInferenceId: any) {
  return parser.parseTermDefinition({
    definingStatement: "= ∅ ∅",
    definitionPredicate: "= $0 ∅",
    defaultValue: "∅",
    premises: [],
    disambiguatorAdders: [],
    value,
    justificationInferenceId
  });
}

function renderTermDefinitionEditor(definition: any): ReactTestRenderer {
  let result: any;
  act(() => {
    result = renderer.create(<DisplaySettingsContext.Provider value={{variableDefinitions: {statements: [], terms: []}} as any}>
      <TermDefinitionEditor url="/term" definition={definition}/>
    </DisplaySettingsContext.Provider>);
  });
  return result;
}

describe("parsing chapter entries", () => {
  const createEntryWithValue = (value: any) => ({type: "termDefinition", url: "/term", entry: {definingStatement: "= ∅ ∅", defaultValue: "∅", premises: [], value}});

  it("should parse the value of a term defined by equality", () => {
    const [parsed] = parser.parseEntries([createEntryWithValue("∅")]);
    expect(parsed.entry.value).toBeInstanceOf(DefinedExpression);
    expect(parsed.entry.value.serialize()).toBe("∅");
  });

  it("should leave a term defined by a property without a value", () => {
    const [parsed] = parser.parseEntries([createEntryWithValue(null)]);
    expect(parsed.entry.value).toBeNull();
    expect(parsed.entry.definingStatement).toBeInstanceOf(DefinedExpression);
  });
});

describe("term definition editor", () => {
  it("should edit the value of a term defined by equality", () => {
    const definition = parseTermDefinitionWithValueAndJustification("∅", null);
    expect(definition.value.serialize()).toBe("∅");
    const root = renderTermDefinitionEditor(definition).root;
    expect(root.findByProps({className: "value"}).props.initialValue).toBe("∅");
    expect(root.findAllByProps({className: "definition"})).toEqual([]);
  });

  it("should edit the property and justification of a term defined by a property together", async () => {
    (fetchJson as jest.Mock).mockRejectedValue("Not justified");
    const definition = parseTermDefinitionWithValueAndJustification(null, "some-id");
    expect(definition.value).toBeNull();
    const testRenderer = renderTermDefinitionEditor(definition);
    const root = testRenderer.root;
    expect(root.findByProps({className: "definition"}).props.value).toBe("= _ ∅");
    act(() => root.findByProps({value: "some-id", type: "text", readOnly: false}).props.onChange({target: {value: "new-id"}}));
    await act(async () => { await root.findAll(n => n.type === "button")[0].props.onClick({}); });
    expect(fetchJson).toHaveBeenCalledWith("/term/property", {method: "PUT", body: {definition: "= _ ∅", justification: "new-id"}});
    expect(JSON.stringify(testRenderer.toJSON())).toContain("Not justified");
  });
});
