import * as path from "path";
import React, {useContext, useState} from "react";
import Button from "react-bootstrap/Button";
import Form from "react-bootstrap/Form";
import InputGroup from "react-bootstrap/InputGroup";
import {Expression} from "../../../models/Expression";
import {fetchJson} from "../../../utils";
import {DisplaySettingsContext} from "../../DisplaySettings";
import ErrorAlert from "../../helpers/ErrorAlert";
import InputWithShorthandReplacement from "../../helpers/InputWithShorthandReplacement";
import EditableProperty from "./EditableProperty";

export type TermDefinitionModel = {
  definitionPredicate: Expression
  value?: Expression
  justificationInferenceId?: string
}
type TermDefinitionEditorProps = {
  url: string
  definition: TermDefinitionModel
}

// Edits what a term is defined to be: either the value it's equal to, or the property it has along with its justification
export function TermDefinitionEditor({url, definition}: TermDefinitionEditorProps) {
  const {variableDefinitions} = useContext(DisplaySettingsContext);
  const initialPredicate = definition.definitionPredicate.serializeNicely([["_"]], variableDefinitions);
  const [predicate, setPredicate] = useState(initialPredicate);
  const [justification, setJustification] = useState(definition.justificationInferenceId || "");
  const [saving, setSaving] = useState(false);
  const [error, setError] = useState<any>(null);
  const onError = (e: any) => setError(e?.message || e || "Unknown error");

  // The page is reloaded, as the links to the justification and the usages may have changed
  const save = async (endpoint: string, body: any) => {
    setError(null);
    await fetchJson(path.join(url, endpoint), {method: "PUT", body});
    window.location.reload();
  };
  const saveProperty = async () => {
    setSaving(true);
    try {
      await save("property", {definition: predicate, justification});
    } catch (e) {
      onError(e);
    } finally {
      setSaving(false);
    }
  };

  return <>
    <ErrorAlert error={error} setError={setError}/>
    {definition.value ?
      <EditableProperty label="Value"
                        initialValue={definition.value.serializeNicely([], variableDefinitions)}
                        onSave={(newValue: string) => save("value", newValue)}
                        onError={onError}
                        inputType={InputWithShorthandReplacement}/> :
      <InputGroup className="mb-2">
        <InputGroup.Prepend><InputGroup.Text>Definition</InputGroup.Text></InputGroup.Prepend>
        <InputWithShorthandReplacement value={predicate} onChange={setPredicate} readOnly={saving}/>
        <InputGroup.Prepend><InputGroup.Text>Justification</InputGroup.Text></InputGroup.Prepend>
        <Form.Control type="text" value={justification} onChange={(e: React.ChangeEvent<HTMLInputElement>) => setJustification(e.target.value)} readOnly={saving}/>
        <InputGroup.Append>
          <Button variant="success" disabled={saving} onClick={saveProperty}><span className={saving ? "fas fa-spin fa-spinner" : "fas fa-check"}/></Button>
        </InputGroup.Append>
      </InputGroup>}
  </>;
}
