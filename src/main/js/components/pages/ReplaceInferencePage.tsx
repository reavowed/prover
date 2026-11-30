import React, {useState} from "react";
import Alert from "react-bootstrap/Alert";
import Button from "react-bootstrap/Button";
import Form from "react-bootstrap/Form";
import {fetchJson} from "../../utils";
import AvailableEntriesContext, {AvailableEntriesProps, createAvailableEntries} from "../AvailableEntriesContext";
import {Inference} from "../definitions/EntryDefinitions";
import ErrorAlert from "../helpers/ErrorAlert";
import {InferenceSummary} from "../InferenceSummary";
import {Page} from "./Page";
import InferenceAutosuggest from "./theorem/steps/proving/components/InferenceAutosuggest";
import {
  getInferenceSuggestionValue,
  InferenceSuggestion,
  renderInferenceSuggestion
} from "./theorem/steps/proving/components/inferenceSuggestions";

type InferenceSelectorProps = {
  title: string
  inference: Inference | null
  setInference: (inference: Inference | null) => void
  fetchSuggestions: (searchText: string) => Promise<InferenceSuggestion[]>
  autofocus?: boolean
  readOnly: boolean
}
function InferenceSelector({title, inference, setInference, fetchSuggestions, autofocus, readOnly}: InferenceSelectorProps) {
  return <Form.Group>
    <Form.Label><strong>{title}</strong></Form.Label>
    {/* Editing the text clears the selection, so that we never replace an inference other than the one displayed */}
    <InferenceAutosuggest
      autofocus={autofocus}
      fetchSuggestions={fetchSuggestions}
      onValueChange={() => setInference(null)}
      setSelectedSuggestion={(suggestion: InferenceSuggestion) => setInference(suggestion.inference)}
      getSuggestionValue={getInferenceSuggestionValue}
      renderSuggestion={renderInferenceSuggestion}
      readOnly={readOnly} />
    {inference && <div className="mt-2"><InferenceSummary inference={inference}/></div>}
  </Form.Group>;
}

function getErrorMessage(error: unknown): string {
  return (error instanceof Error ? error.message : error as string) || "Unknown error";
}

export function ReplaceInferencePage(props: AvailableEntriesProps) {
  const [availableEntries] = useState(() => createAvailableEntries(props));
  const [oldInference, setOldInference] = useState<Inference | null>(null);
  const [newInference, setNewInference] = useState<Inference | null>(null);
  const [saving, setSaving] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const [successMessage, setSuccessMessage] = useState<string | null>(null);

  const createSuggestionFetcher = (path: string) => (searchText: string): Promise<InferenceSuggestion[]> =>
    fetchJson(`/replaceInference/${path}?${new URLSearchParams({searchText})}`, undefined)
      .then(suggestions => availableEntries.parser.parsePossibleInferences(suggestions))
      .catch(e => {
        setError(getErrorMessage(e));
        return [];
      });

  const isSameInference = !!oldInference && !!newInference && oldInference.id === newInference.id;

  const replaceInference = () => {
    if (!oldInference || !newInference || isSameInference || saving) return;
    setSaving(true);
    setError(null);
    setSuccessMessage(null);
    fetchJson(`/replaceInference?${new URLSearchParams({old: oldInference.id, new: newInference.id})}`, {method: "POST"})
      .then(() => setSuccessMessage(`Replaced "${oldInference.name}" with "${newInference.name}"`))
      .catch(e => setError(getErrorMessage(e)))
      .then(() => setSaving(false));
  };

  return <AvailableEntriesContext.Provider value={availableEntries}>
    <Page breadcrumbs={null}>
      <h3 className="mt-3">Replace Inference</h3>
      <ErrorAlert error={error} setError={setError}/>
      {successMessage && <Alert variant="success" onClose={() => setSuccessMessage(null)} dismissible>{successMessage}</Alert>}
      <InferenceSelector title="Old inference"
                         inference={oldInference}
                         setInference={setOldInference}
                         fetchSuggestions={createSuggestionFetcher("suggestOldInferences")}
                         autofocus
                         readOnly={saving}/>
      <InferenceSelector title="New inference"
                         inference={newInference}
                         setInference={setNewInference}
                         fetchSuggestions={createSuggestionFetcher("suggestNewInferences")}
                         readOnly={saving}/>
      {isSameInference && <p className="text-danger">The old and new inferences are the same.</p>}
      <Button onClick={replaceInference} disabled={!oldInference || !newInference || isSameInference || saving}>
        {saving ? "Replacing..." : "Replace"}
      </Button>
    </Page>
  </AvailableEntriesContext.Provider>;
}
