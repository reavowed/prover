import React, {useContext} from "react";
import ProofContext from "../../ProofContext";
import {createSubmitFunctionForStepDefinitionEndpointFromInference} from "./components/stepDefinitionSubmitFunctions";
import {InferenceFinder} from "./components/InferenceFinder";

export default function ProveCurrentTargetByInference({path, onError}) {
  const context = useContext(ProofContext);
  const getInferenceSuggestions = (searchText) => {
    return context.fetchJsonForStep(path, `suggestInferencesForExistingTarget?searchText=${encodeURIComponent(searchText)}`);
  };;
  const getQueryString = (inference, wrappingDefinitions, extractionDefinition) => {
    return `inferenceId=${encodeURIComponent(inference.id)}&targetUnwrappers=${encodeURIComponent(wrappingDefinitions.join(","))}&conclusionExtractionDefinition=${encodeURIComponent(JSON.stringify(extractionDefinition))}`;
  };
  const fetchPossiblePremises = (inference, wrappingDefinitions, extractionDefinition) => {
    return context.fetchJsonForStep(path, `possiblePremisesForCurrentTarget?${getQueryString(inference, wrappingDefinitions, extractionDefinition)}`)
      .then(context.parser.parsePossibleConclusion);
  };
  // Resolves to {premiseMatch: {premiseIndex, matchIndex} | null} if there's a premise choice that can be submitted
  // without adding any new targets, or null otherwise
  const fetchAutoSubmitCandidate = (inference, wrappingDefinitions, extractionDefinition) => {
    return context.fetchJsonForStep(path, `autoSubmitCandidateForCurrentTarget?${getQueryString(inference, wrappingDefinitions, extractionDefinition)}`);
  };
  const proveWithInference = createSubmitFunctionForStepDefinitionEndpointFromInference(context.fetchJsonForStepAndInsertAndReplace, path, "", "PUT", onError);
  return <InferenceFinder title='Select Inference'
                          getInferenceSuggestions={getInferenceSuggestions}
                          fetchPossiblePremises={fetchPossiblePremises}
                          submit={proveWithInference}
                          fetchAutoSubmitCandidate={fetchAutoSubmitCandidate}
                          autofocus/>
}
