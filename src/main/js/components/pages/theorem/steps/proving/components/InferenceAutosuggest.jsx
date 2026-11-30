import React from "react";
import Autosuggest from "react-autosuggest";
import styled from "styled-components";
import PrettifiedAutosuggest from "../../../../../helpers/PrettifiedAutosuggest";

export default class InferenceAutosuggest extends React.Component {
  constructor(...args) {
    super(...args);
    this.autoSuggestRef = React.createRef();
    this.state = {
      autosuggestValue: "",
      valueCurrentlyBeingFetched: null,
      lastFetchResult: null,
      suggestions: []
    }
  }
  componentDidMount() {
    if (this.props.autofocus) {
      this.autoSuggestRef.current.input.focus();
    }
  }

  componentDidUpdate(prevProps) {
    // Suggestions that were fetched from a different source can't be reused
    if (prevProps.suggestionSource !== this.props.suggestionSource) {
      this.setState({suggestions: [], lastFetchResult: null, valueCurrentlyBeingFetched: null});
    }
  }

  onAutosuggestChange = (event, { newValue }) => {
    this.setState({autosuggestValue: newValue});
    this.props.onValueChange && this.props.onValueChange(newValue);
  };
  onSuggestionsFetchRequested = ({value}) => {
    if (this.state.lastFetchResult && this.state.lastFetchResult.value === value) {
      this.setState({suggestions: this.state.lastFetchResult.suggestions})
    } else if (value !== this.state.valueCurrentlyBeingFetched) {
      const {suggestionSource} = this.props;
      this.setStatePromise({valueCurrentlyBeingFetched: value})
        .then(() => this.props.fetchSuggestions(value))
        .then(suggestions => {
          if (this.state.autosuggestValue === value && this.props.suggestionSource === suggestionSource) {
            this.setState({
              suggestions,
              valueCurrentlyBeingFetched: null,
              lastFetchResult: {value, suggestions}
            })
          }
        });
    }
  };
  onSuggestionsClearRequested = () => {
    this.setState({suggestions: []});
  };
  onSuggestionSelected = (event, {suggestion}) => {
    this.props.setSelectedSuggestion(suggestion);
  };

  render() {
    const {getSuggestionValue, renderSuggestion, readOnly} = this.props;

    return <PrettifiedAutosuggest
      ref={this.autoSuggestRef}
      suggestions={this.state.suggestions}
      onSuggestionsFetchRequested={this.onSuggestionsFetchRequested}
      onSuggestionsClearRequested={this.onSuggestionsClearRequested}
      onSuggestionSelected={this.onSuggestionSelected}
      shouldRenderSuggestions={() => true}
      getSuggestionValue={getSuggestionValue}
      renderSuggestion={renderSuggestion}
      inputProps={{value: this.state.autosuggestValue, onChange: this.onAutosuggestChange, className:"form-control", readOnly}} />
  }
}
