import _ from "lodash";
import React from "react";
import renderer, {act} from "react-test-renderer";
import {CopiableExpression} from "../../../main/js/components/expressions/ExpressionComponent";
import ProofContext from "../../../main/js/components/pages/theorem/ProofContext";
import PremiseChooser from "../../../main/js/components/pages/theorem/steps/proving/components/PremiseChooser";
import Rewriter from "../../../main/js/components/pages/theorem/steps/proving/components/Rewriter";
import {Parser} from "../../../main/js/Parser";

jest.mock("../../../main/js/components/expressions/ExpressionComponent", () => ({CopiableExpression: () => null}));
jest.mock("../../../main/js/components/pages/theorem/steps/proving/components/InferenceAutosuggest", () => ({__esModule: true, default: () => null}));
jest.mock("../../../main/js/components/pages/theorem/steps/proving/components/PremiseChooser", () => ({__esModule: true, default: () => null}));

const parser = new Parser({}, {}, {}, {});
const firstRoundSuggestion = {statement: "t0", reference: null, rewriteSuggestions: [{path: [], result: "t1"}]};
const secondRoundSuggestion = {statement: "t1", reference: null, rewriteSuggestions: [{path: [], result: "t2"}]};

async function renderRewriter() {
  const requestedUrls = [];
  const proofContext = {
    parser,
    setHighlightingAction: jest.fn(),
    clearHighlightingAction: jest.fn(),
    fetchJsonForStep: (path, url) => {
      requestedUrls.push(url);
      return Promise.resolve([requestedUrls.length === 1 ? firstRoundSuggestion : secondRoundSuggestion]);
    }
  };
  const onSave = jest.fn(() => Promise.resolve());
  let rendered;
  await act(async () => {
    rendered = renderer.create(<ProofContext.Provider value={proofContext}>
      <Rewriter title="Rewriting" expression={parser.parseExpression("t0")} path={[0]} onSave={onSave} availableEntries={{}} />
    </ProofContext.Provider>);
  });
  const premiseChooser = () => rendered.root.findByType(PremiseChooser).props;
  const rewritableTerms = () => rendered.root.findByType(CopiableExpression).props.actionHighlights;
  return {
    requestedUrls,
    onSave,
    proofContext,
    availablePremises: () => premiseChooser().availablePremises.map(p => p.statement.serialize()),
    rewritableTerms,
    rewriteUsingOnlyPremise: () => {
      act(() => premiseChooser().setPremise(premiseChooser().availablePremises[0]));
      act(() => rewritableTerms()[0].action());
    },
    clickButton: text => act(async () => { rendered.root.findAll(e => e.type === "button" && e.children.includes(text))[0].props.onClick(); })
  };
}

describe("rewriting again", () => {
  it("should load premise suggestions for the rewritten expression", async () => {
    const rewriter = await renderRewriter();
    rewriter.rewriteUsingOnlyPremise();
    await rewriter.clickButton("Again");
    expect(rewriter.requestedUrls).toEqual([
      "rewritePremiseSuggestions?expression=t0&pathsAlreadyRewritten=",
      "rewritePremiseSuggestions?expression=t1&pathsAlreadyRewritten="
    ]);
    expect(rewriter.availablePremises()).toEqual(["t1"]);
  });

  it("should not allow the previous rewrites to be reapplied", async () => {
    const rewriter = await renderRewriter();
    rewriter.rewriteUsingOnlyPremise();
    await rewriter.clickButton("Again");
    expect(rewriter.rewritableTerms()).toEqual([]);
  });

  it("should not offer the previous premises while loading the new ones", async () => {
    const rewriter = await renderRewriter();
    rewriter.rewriteUsingOnlyPremise();
    rewriter.proofContext.fetchJsonForStep = () => new Promise(_.noop);
    await rewriter.clickButton("Again");
    expect(rewriter.availablePremises()).toEqual([]);
    expect(rewriter.proofContext.clearHighlightingAction).toHaveBeenCalled();
  });

  it("should save the rewrites of each round separately", async () => {
    const rewriter = await renderRewriter();
    rewriter.rewriteUsingOnlyPremise();
    await rewriter.clickButton("Again");
    rewriter.rewriteUsingOnlyPremise();
    await rewriter.clickButton("Save");
    expect(rewriter.onSave.mock.calls[0][0]).toMatchObject([
      [{path: [], serializedPremiseStatement: "t0"}],
      [{path: [], serializedPremiseStatement: "t1"}]
    ]);
  });
});
