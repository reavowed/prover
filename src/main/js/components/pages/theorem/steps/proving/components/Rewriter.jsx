import _ from "lodash";
import React from "react";
import {Button} from "react-bootstrap";
import Form from "react-bootstrap/Form";
import AddBoundVariableLists from "../../../../../expressions/boundVariables/AddBoundVariableLists";
import {CopiableExpression} from "../../../../../expressions/ExpressionComponent";
import InferenceAutosuggest from "./InferenceAutosuggest";
import PremiseChooser from "./PremiseChooser";
import SuggestionDropdownElement from "./SuggestionDropdownElement";
import ProofContext from "../../../ProofContext";

export default class Rewriter extends React.Component {
  static contextType = ProofContext;
  constructor(...args) {
    super(...args);
    this.state = {
      currentExpression: this.props.expression,
      availableRewrites: [],
      chosenRewrites: [[]],
      saving: false
    };
  }
  componentDidMount() {
    this.loadPremiseSuggestions(this.state.currentExpression, this.getCurrentPaths());
  }
  componentWillUnmount() {
    this.cancelPremiseSuggestions();
  }

  getCurrentPaths = () => _.map(this.state.chosenRewrites[this.state.chosenRewrites.length - 1], r => r.path);

  fetchRewriteSuggestions = (searchText) => {
    const serializedExpression = encodeURIComponent(this.state.currentExpression.serialize());
    const serializedPaths = _.map(this.getCurrentPaths(), p => p.join(".")).join(",");
    return this.context.fetchJsonForStep(
      this.props.path,
      `rewriteSuggestions?searchText=${searchText}&expression=${serializedExpression}&pathsAlreadyRewritten=${serializedPaths}`
    ).then(this.context.parser.parseInferenceRewriteSuggestions)
  };

  loadPremiseSuggestions = (expression, pathsAlreadyRewritten) => {
    this.context.fetchJsonForStep(this.props.path, `rewritePremiseSuggestions?expression=${encodeURIComponent(expression.serialize())}&pathsAlreadyRewritten=${_.map(pathsAlreadyRewritten, p => p.join(".")).join(",")}`)
      .then((suggestions) => {
        this.setState({premiseSuggestions: this.context.parser.parsePremiseRewriteSuggestions(suggestions)}, () => this.resetPremiseSuggestions());
      });
  };
  resetPremiseSuggestions = () => {
    const highlightingActions = _.map(this.state.premiseSuggestions, s => { return {reference: s.reference, action: () => {
        this.onPremiseSelected(s);
        this.context.setHighlightingAction(highlightingActions, [s.reference]);
      }}});
    this.context.setHighlightingAction(highlightingActions);
  };
  cancelPremiseSuggestions = () => {
    this.setState({premiseSuggestions: []});
    this.context.clearHighlightingAction();
  };

  onInferenceSelected = (selectedInferenceSuggestion) => {
    const currentPaths = this.getCurrentPaths();
    const availableRewrites = _.chain(selectedInferenceSuggestion.rewriteSuggestions)
      .filter(({path}) => !_.some(currentPaths, currentPath => _.startsWith(path, currentPath)))
      .map(({path, result}) => { return { path, replacementExpression: result, rewrite: { path, inferenceId: selectedInferenceSuggestion.inference.id, extractionDefinition: selectedInferenceSuggestion.extractionDefinition }}})
      .value();
    this.setState({availableRewrites});
    this.resetPremiseSuggestions();
  };
  onPremiseSelected = (selectedPremiseSuggestion) => {
    const currentPaths = this.getCurrentPaths();
    const availableRewrites = selectedPremiseSuggestion ?
      _.chain(selectedPremiseSuggestion.rewriteSuggestions)
        .filter(s => !_.some(currentPaths, path => _.startsWith(s.path, path)))
        .map(s => { return { path: s.path, replacementExpression: s.result, rewrite: {path: s.path, serializedPremiseStatement: selectedPremiseSuggestion.statement.serialize(), reverse: s.reverse }}})
        .value() :
      [];
    this.setState({availableRewrites, selectedPremiseSuggestion});
  };

  onExpressionClickedForRewrite = (path, replacementExpression, rewrite) => {
    const {chosenRewrites: currentChosenRewrites, availableRewrites} = this.state;
    const [replacedExpression, rewritePaths] = this.state.currentExpression.replaceAtPath(path, replacementExpression);
    const newChosenRewrites = _.map(rewritePaths, p => _.find(availableRewrites, r => _.isEqual(r.path, p)).rewrite);
    this.setState({
      currentExpression: replacedExpression,
      chosenRewrites: [...currentChosenRewrites.slice(0, currentChosenRewrites.length - 1), [...currentChosenRewrites[currentChosenRewrites.length - 1], ...newChosenRewrites]]
    });
  };

  save = () => {
    return new Promise((resolve => this.setState({saving: true}, resolve)))
      .then(() => this.props.onSave(this.state.chosenRewrites))
      .catch(() => {})
      .then(() => this.setState({saving: false}));
  };

  again = () => {
    this.cancelPremiseSuggestions();
    this.setState({
      availableRewrites: [],
      chosenRewrites: [...this.state.chosenRewrites, []],
      inferenceSuggestions: [],
      selectedInferenceSuggestion: null,
      selectedPremiseSuggestion: null
    }, () => this.loadPremiseSuggestions(this.state.currentExpression, this.getCurrentPaths()));
  };

  render() {
    const {title, availableEntries} = this.props;
    const {currentExpression, availableRewrites, chosenRewrites, saving, premiseSuggestions, selectedPremiseSuggestion} = this.state;
    const currentPaths = this.getCurrentPaths();

    const actionHighlights = availableRewrites.map(({path, replacementExpression, rewrite}) => { return { path, action: () => this.onExpressionClickedForRewrite(path, replacementExpression, rewrite)}})
    const staticHighlights = _.map(currentPaths, path => { return {path}});

    let getSuggestionValue = s => s.inference.name;
    let renderSuggestion = s => <SuggestionDropdownElement
      mainElement={getSuggestionValue(s)}
      hoverElement={<AddBoundVariableLists variableLists={s.additionalBoundVariables}><CopiableExpression expression={s.source} /> -&gt; <CopiableExpression expression={s.result} /></AddBoundVariableLists>} />;

    const saveDisabled = saving || chosenRewrites.length === 0 || chosenRewrites[chosenRewrites.length - 1].length === 0;

    return <>
      <Form.Group>
        <Form.Label><strong>{title}</strong></Form.Label>
        <div>
          <CopiableExpression expression={currentExpression} actionHighlights={actionHighlights} staticHighlights={staticHighlights} />
        </div>
      </Form.Group>
      <Form.Group>
        <Form.Label><strong>Inference</strong></Form.Label>
        <InferenceAutosuggest
          key={chosenRewrites.length} // Force reset when Again button is clicked
          autofocus
          fetchSuggestions={this.fetchRewriteSuggestions}
          setSelectedSuggestion={this.onInferenceSelected}
          getSuggestionValue={getSuggestionValue}
          renderSuggestion={renderSuggestion}
          readOnly={saving} />
      </Form.Group>
      <PremiseChooser availablePremises={premiseSuggestions || []} premise={selectedPremiseSuggestion} setPremise={this.onPremiseSelected} availableEntries={availableEntries} title="Premise" />
      <Form.Group>
        <Button variant="success" onClick={this.save} disabled={saveDisabled}>{saving ? <span className="fas fa-spin fa-spinner"/>  : "Save"}</Button>
        <Button variant="primary" className="ml-1" onClick={this.again} disabled={saveDisabled}>Again</Button>
      </Form.Group>
    </>
  }
};
