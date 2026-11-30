import _ from "lodash";
import React from "react";
import Form from "react-bootstrap/Form";
import {renderToString} from "react-dom/server";
import AvailableEntriesContext from "../../../../../AvailableEntriesContext";
import DisplaySettings, {DisplaySettingsContext} from "../../../../../DisplaySettings";
import BoundVariableListContext from "../../../../../expressions/boundVariables/BoundVariableListContext";
import {CopiableExpression, ExpressionComponent} from "../../../../../expressions/ExpressionComponent";
import {joinAsList} from "../../../../../helpers/reactFunctions";
import ProofContext from "../../../ProofContext";
import ConclusionChooser from "./ConclusionChooser";
import InferenceAutosuggest from "./InferenceAutosuggest";
import SuggestionDropdownElement from "./SuggestionDropdownElement";


export class InferenceFinder extends React.Component {
  static contextType = ProofContext;
  constructor(...args) {
    super(...args);
    this.ref = React.createRef();
    this.autoSuggestRef = React.createRef();
    this.state = {
      saving: false,
      premiseSuggestions: null,
      selectedInference: null,
      selectedTarget: null,
      selectionId: 0,
      selectedConclusion: null,
      selectedPremises: []
    };
  }
  componentDidMount() {
    if (this.props.focusOnMount) {
      this.autoSuggestRef.current.input.focus();
      this.ref.current.scrollIntoView();
    }
  }
  fetchPossibleInferences = (value) => {
    return this.props.getInferenceSuggestions(value)
      .then(suggestionsJson => this.context.parser.parsePossibleInferences(suggestionsJson))
  };
  setSelectedInference = (selectedInference) => {
    // The inference and target must be updated together, so that we never render one inference with another's target
    const {possibleTargets} = selectedInference;
    const selectedTarget = possibleTargets && possibleTargets.length === 1 ? possibleTargets[0] : null;
    return this.updateSelection({selectedInference, selectedTarget});
  };
  setSelectedTarget = (selectedTarget) => {
    return this.updateSelection({selectedTarget});
  };
  // Changing selectionId remounts the conclusion chooser, as its state is only meaningful for a single selection
  updateSelection = (newSelection) => {
    return new Promise(resolve => this.setState(({selectionId}) => ({...newSelection, selectionId: selectionId + 1}), resolve));
  };
  submit = (selectedConclusion, selectedSubstitutionValues, premiseStatements, conclusionStatement) => {
    return this.submitWithSelectedValues(this.state.selectedInference, this.state.selectedTarget, selectedConclusion, selectedSubstitutionValues, premiseStatements, conclusionStatement);
  };
  submitWithSelectedValues = (selectedInference, selectedTarget, selectedConclusion, substitutionValues, premiseStatements, conclusionStatement) => {
    const promise = new Promise((resolve) => this.setState({saving: true}, resolve))
      .then(() => this.props.onSaving && this.props.onSaving(true))
      .then(() => this.props.submit(selectedInference, selectedTarget, selectedConclusion, substitutionValues, premiseStatements, conclusionStatement));
    promise.catch(() => {})
      .then(() => this.setState({saving: false}))
      .then(() => this.props.onSaving && this.props.onSaving(false));
    return promise;
  };

  render() {
    const disabled = this.props.disabled || this.state.saving;

    const {title, autofocus} = this.props;
    const {selectedInference, selectedTarget} = this.state;

    let getSuggestionValue = s => s.inference.name;
    let renderSuggestion = s => <SuggestionDropdownElement
      mainElement={getSuggestionValue(s)}
      hoverElement={<AvailableEntriesContext.Consumer>{availableEntries =>
        <DisplaySettingsContext.Provider value={DisplaySettings.forInferenceSummary(s.inference, availableEntries)}>
          { s.inference.premises.length && <>
            {joinAsList(s.inference.premises.map(p => <CopiableExpression expression={p}/>), false)}
            {" ⊢ "}
          </>}
          <CopiableExpression expression={s.inference.conclusion}/>
        </DisplaySettingsContext.Provider>
      }</AvailableEntriesContext.Consumer>} />;

    const possibleTargets = selectedInference && selectedInference.possibleTargets;
    const possibleConclusions = (selectedInference && selectedInference.possibleConclusions) || (selectedTarget && selectedTarget.possibleConclusions);

    return <div ref={this.ref}>
      <Form.Group>
        <Form.Label><strong>{title}</strong></Form.Label>
        <InferenceAutosuggest
          autofocus={autofocus}
          fetchSuggestions={this.fetchPossibleInferences}
          setSelectedSuggestion={this.setSelectedInference}
          getSuggestionValue={getSuggestionValue}
          renderSuggestion={renderSuggestion}
          readOnly={disabled} />
      </Form.Group>
      {possibleTargets && possibleTargets.length === 1 &&
      <BoundVariableListContext.Consumer>{boundVariableLists =>
        <Form.Group>
          <Form.Label><strong>Target</strong></Form.Label>
          <div><CopiableExpression expression={possibleTargets[0].target} boundVariableLists={[...boundVariableLists, ...possibleTargets[0].additionalBoundVariables]}/></div>
        </Form.Group>
      }</BoundVariableListContext.Consumer>
      }
      {possibleTargets && possibleTargets.length > 1 && <BoundVariableListContext.Consumer>{boundVariableLists =>
        <AvailableEntriesContext.Consumer>{availableEntries =>
          <DisplaySettingsContext.Consumer>{displaySettings =>
          <Form.Group>
            <Form.Label><strong>Choose target</strong></Form.Label>
            <Form.Control as="select"
                          value={selectedTarget ? _.indexOf(possibleTargets, selectedTarget) : ""}
                          onChange={e => this.setSelectedTarget(possibleTargets[e.target.value])}
                          readOnly={disabled}>
              <option value=""/>
              {possibleTargets.map(({target, additionalBoundVariables}, index) =>
                <option key={index} value={index} dangerouslySetInnerHTML={{__html: renderToString(<ExpressionComponent expression={target} boundVariableLists={[...boundVariableLists, ...additionalBoundVariables]} availableEntries={availableEntries} displaySettings={displaySettings}/>)}}/>
              )}
            </Form.Control>
          </Form.Group>
          }</DisplaySettingsContext.Consumer>
        }</AvailableEntriesContext.Consumer>
      }</BoundVariableListContext.Consumer>}
      {possibleConclusions && <ConclusionChooser key={this.state.selectionId}
                                                 possibleConclusions={possibleConclusions}
                                                 conclusionVariableDefinitions={selectedInference.inference.variableDefinitions}
                                                 defaultConclusionStatement={selectedInference.inference.conclusion}
                                                 fetchPossiblePremises={(selectedConclusion) => this.props.fetchPossiblePremises(selectedInference.inference, selectedTarget.wrappingDefinitions, selectedConclusion.extractionDefinition)}
                                                 submit={this.submit}
                                                 fetchAutoSubmitCandidate={this.props.fetchAutoSubmitCandidate && ((selectedConclusion) => this.props.fetchAutoSubmitCandidate(selectedInference.inference, selectedTarget.wrappingDefinitions, selectedConclusion.extractionDefinition))}
                                                 disabled={disabled}
                                                 boundVariableListsForPremises={[]}
                                                 boundVariableListsForSubstitutions={selectedTarget ? selectedTarget.additionalBoundVariables : []}/>}
    </div>;
  }
}
