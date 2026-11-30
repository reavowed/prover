import React, {useState} from "react";
import Alert from "react-bootstrap/Alert";
import Button from "react-bootstrap/Button";
import Form from "react-bootstrap/Form";
import {fetchJson} from "../../utils";
import AvailableEntriesContext, {AvailableEntriesProps, createAvailableEntries} from "../AvailableEntriesContext";
import ErrorAlert from "../helpers/ErrorAlert";
import {InferenceSummary} from "../InferenceSummary";
import {Page} from "./Page";
import InferenceAutosuggest from "./theorem/steps/proving/components/InferenceAutosuggest";
import {
  getInferenceSuggestionValue,
  InferenceSuggestion,
  renderInferenceSuggestion
} from "./theorem/steps/proving/components/inferenceSuggestions";

type TheoremSuggestion = InferenceSuggestion & {
  bookKey: string
  chapterKey: string
  theoremKey: string
}

type SuggestionSelectorProps<T extends InferenceSuggestion> = {
  title: string
  selection: T | null
  setSelection: (selection: T | null) => void
  fetchSuggestions: (searchText: string) => Promise<T[]>
  suggestionSource: string
  onTextChange?: (text: string) => void
  autofocus?: boolean
  readOnly: boolean
}
function SuggestionSelector<T extends InferenceSuggestion>({title, selection, setSelection, onTextChange, ...otherProps}: SuggestionSelectorProps<T>) {
  return <Form.Group>
    <Form.Label><strong>{title}</strong></Form.Label>
    {/* Editing the text clears the selection, so that we never act on something other than what's displayed */}
    <InferenceAutosuggest
      {...otherProps}
      onValueChange={(text: string) => {
        setSelection(null);
        onTextChange && onTextChange(text);
      }}
      setSelectedSuggestion={setSelection}
      getSuggestionValue={getInferenceSuggestionValue}
      renderSuggestion={renderInferenceSuggestion} />
    {selection && <div className="mt-2"><InferenceSummary inference={selection.inference}/></div>}
  </Form.Group>;
}

function getErrorMessage(error: unknown): string {
  return (error instanceof Error ? error.message : error as string) || "Unknown error";
}

export function ReplaceInferencePage(props: AvailableEntriesProps) {
  const [availableEntries] = useState(() => createAvailableEntries(props));
  const [theorem, setTheorem] = useState<TheoremSuggestion | null>(null);
  const [theoremText, setTheoremText] = useState("");
  const [oldSelection, setOldSelection] = useState<InferenceSuggestion | null>(null);
  const [newSelection, setNewSelection] = useState<InferenceSuggestion | null>(null);
  const [saving, setSaving] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const [successMessage, setSuccessMessage] = useState<string | null>(null);

  const oldInference = oldSelection && oldSelection.inference;
  const newInference = newSelection && newSelection.inference;
  const baseUrl = "/replaceInference";
  const scopedUrl = theorem ? [baseUrl, ...[theorem.bookKey, theorem.chapterKey, theorem.theoremKey].map(encodeURIComponent)].join("/") : baseUrl;

  const createSuggestionFetcher = (url: string) => (searchText: string): Promise<any[]> =>
    fetchJson(`${url}?${new URLSearchParams({searchText})}`, undefined)
      .then(suggestions => availableEntries.parser.parsePossibleInferences(suggestions))
      .catch(e => {
        setError(getErrorMessage(e));
        return [];
      });

  const isSameInference = !!oldInference && !!newInference && oldInference.id === newInference.id;
  // Unselected text must not be taken to mean every theorem
  const isTheoremUnselected = !theorem && theoremText.trim() !== "";
  const canReplace = !!oldInference && !!newInference && !isSameInference && !isTheoremUnselected && !saving;

  const replaceInference = () => {
    if (!oldInference || !newInference || !canReplace) return;
    setSaving(true);
    setError(null);
    setSuccessMessage(null);
    fetchJson(`${scopedUrl}?${new URLSearchParams({old: oldInference.id, new: newInference.id})}`, {method: "POST"})
      .then(() => setSuccessMessage(`Replaced "${oldInference.name}" with "${newInference.name}" in ${theorem ? `"${theorem.inference.name}"` : "all theorems"}`))
      .catch(e => setError(getErrorMessage(e)))
      .then(() => setSaving(false));
  };

  return <AvailableEntriesContext.Provider value={availableEntries}>
    <Page breadcrumbs={null}>
      <h3 className="mt-3">Replace Inference</h3>
      <ErrorAlert error={error} setError={setError}/>
      {successMessage && <Alert variant="success" onClose={() => setSuccessMessage(null)} dismissible>{successMessage}</Alert>}
      <SuggestionSelector title="Old inference"
                          selection={oldSelection}
                          setSelection={setOldSelection}
                          fetchSuggestions={createSuggestionFetcher(`${scopedUrl}/suggestOldInferences`)}
                          suggestionSource={scopedUrl}
                          autofocus
                          readOnly={saving}/>
      <SuggestionSelector title="New inference"
                          selection={newSelection}
                          setSelection={setNewSelection}
                          fetchSuggestions={createSuggestionFetcher(`${scopedUrl}/suggestNewInferences`)}
                          suggestionSource={scopedUrl}
                          readOnly={saving}/>
      <SuggestionSelector title="Only in theorem (optional)"
                          selection={theorem}
                          setSelection={setTheorem}
                          onTextChange={setTheoremText}
                          fetchSuggestions={createSuggestionFetcher(`${baseUrl}/suggestTheorems`)}
                          suggestionSource={baseUrl}
                          readOnly={saving}/>
      {isSameInference && <p className="text-danger">The old and new inferences are the same.</p>}
      {isTheoremUnselected && <p className="text-danger">Select a theorem from the suggestions, or clear the field to replace in all theorems.</p>}
      <Button onClick={replaceInference} disabled={!canReplace}>
        {saving ? "Replacing..." : theorem ? "Replace in theorem" : "Replace in all theorems"}
      </Button>
    </Page>
  </AvailableEntriesContext.Provider>;
}
