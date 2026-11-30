import _ from "lodash";
import React from "react";
import renderer, {act} from "react-test-renderer";
import {ExpressionDefinition} from "../../../main/js/components/ExpressionDefinition";
import EditableProperty from "../../../main/js/components/pages/components/EditableProperty";
import {Parser} from "../../../main/js/Parser";
import {fetchJson} from "../../../main/js/utils";

jest.mock("../../../main/js/utils", () => ({...jest.requireActual("../../../main/js/utils"), fetchJson: jest.fn()}));
jest.mock("../../../main/js/components/pages/Page", () => ({Page: ({children}: any) => <>{children}</>}));
jest.mock("../../../main/js/components/expressions/ExpressionComponent", () => ({CopiableExpression: (): any => null}));
jest.mock("../../../main/js/components/pages/components/EditableProperty", () => ({__esModule: true, default: (): any => null}));
jest.mock("../../../main/js/components/helpers/InputWithShorthandReplacement", () => ({__esModule: true, default: (): any => null}));

const definitions: any = {
  "apply": {symbol: {baseSymbol: "apply", disambiguator: null, serialized: "apply", forDisplay: "apply"}, baseFormatString: "%1(%2)", numberOfBoundVariables: 0, components: [{type: "term", name: "f", arity: 0}, {type: "term", name: "a", arity: 0}], attributes: []},
  "embed": {symbol: {baseSymbol: "embed", disambiguator: null, serialized: "embed", forDisplay: "embed"}, baseFormatString: "embed", numberOfBoundVariables: 0, components: [], attributes: []}
};
const parser = new Parser(definitions, {}, {}, {});

function renderDisambiguatorAddersProperty(disambiguatorAdders: any[]) {
  const definition = parser.parseTermDefinition({
    symbol: "embed", baseSymbol: "embed", disambiguator: null, componentTypes: [], attributes: [], format: {},
    defaultValue: "embed", definingStatement: "embed", premises: [],
    disambiguatorAdders
  });
  let result: any;
  act(() => {
    result = renderer.create(<ExpressionDefinition url="/term" title="Term Definition" hasDisambiguator
                                                   definition={{...definition, title: {capitalize: () => "Embed"}}} setDefinition={_.noop}
                                                   availableEntries={{parser, definitions, disambiguatorAdders: [], displayShorthands: []} as any}
                                                   {...{} as any}/>);
  });
  return result.root.findByProps({label: "Disambiguator Adders"});
}

describe("disambiguator adders", () => {
  it("should be shown even if they use variables that the term doesn't have", () => {
    const property = renderDisambiguatorAddersProperty([{template: "apply $0 a", disambiguator: "ℤ"}, {template: "apply $0 b", disambiguator: "ℚ"}]);
    expect(property.type).toBe(EditableProperty);
    expect(property.props.initialValue).toBe("apply $0 a ℤ\napply $0 b ℚ");
  });

  it("should be saved as disambiguator adders, one per line", async () => {
    (fetchJson as jest.Mock).mockResolvedValue({url: "/term", entry: {}});
    await renderDisambiguatorAddersProperty([]).props.onSave("apply $0 a ℤ\n\n  apply $0 b ℚ ");
    expect(fetchJson).toHaveBeenCalledWith("/term/disambiguatorAdders", {method: "PUT", body: ["apply $0 a ℤ", "apply $0 b ℚ"]});
  });
});
