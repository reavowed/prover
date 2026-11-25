import * as path from "path";
import React, {useContext, useState} from "react";
import Button from "react-bootstrap/Button";
import Form from "react-bootstrap/Form";
import {fetchJson} from "../../utils";
import {DisplaySettingsContext} from "../DisplaySettings";
import BoundVariableListContext from "../expressions/boundVariables/BoundVariableListContext";
import ErrorAlert from "../helpers/ErrorAlert";
import {InlineTextEditor} from "../helpers/InlineTextEditor";
import InputWithShorthandReplacement from "../helpers/InputWithShorthandReplacement";
import {InferenceSummary} from "../InferenceSummary";
import Monospace from "../Monospace";
import {Breadcrumbs} from "./components/Breadcrumbs";
import EditableProperty from "./components/EditableProperty";
import {NavLinks} from "./components/NavLinks";
import Usages from "./components/Usages";
import {Page} from "./Page";
import {serializeVariable} from "./utils/entryFunctions";
import {Inference} from "../definitions/EntryDefinitions";
import {EntryPageProps} from "./EntryPageProps";
import _ from "lodash";
import {VariableDefinition} from "../definitions/DefinitionParts";
import {PremiseRenderer} from "../ResultWithPremises";

export type InferencePageProps = EntryPageProps & {
  inference: Inference
  title: string
  buttons: React.ReactNode
  createPremiseElement: PremiseRenderer
  editable: boolean
  ignored?: boolean
}

export default function InferencePage({inference, title, url, bookLink, chapterLink, previous, next, usages, children, buttons, createPremiseElement, editable, ignored}: React.PropsWithChildren<InferencePageProps>) {
  const displaySettings = useContext(DisplaySettingsContext);
  const boundVariableLists = useContext(BoundVariableListContext) || [];
  const [editing, setEditing] = useState(false);
  const [error, setError] = useState(null);
  const updateName = async (newName: string) => {
    const {url: newUrl} = await fetchJson(path.join(url, "name"), {method: "PUT", body: newName});
    window.location.pathname = newUrl;
  };
  const updatePremises = async (newPremiseText: string) => {
    const newPremises = newPremiseText.split(/\r?\n/).filter(s => s.length);
    await fetchJson(path.join(url, "premises"), {method: "PUT", body: newPremises});
    window.location.reload();
  };
  const updateConclusion = async (newConclusion: string) => {
    await fetchJson(path.join(url, "conclusion"), {method: "PUT", body: newConclusion});
    window.location.reload();
  };
  const updateVariables = async (newVariables: string) => {
    await fetchJson(path.join(url, "variables"), {method: "PUT", body: newVariables});
    window.location.reload();
  };
  const updateIgnored = async (newIgnored: boolean) => {
    try {
      await fetchJson(path.join(url, "ignored"), {method: "PUT", body: newIgnored});
      window.location.reload();
    } catch (e: any) {
      setError(e);
    }
  };
  function serializeVariables(prefix: string, variables: VariableDefinition[]) {
    if (variables.length > 0) {
      return prefix + " (" + variables.map(serializeVariable).join(", ") + ")"
    }
  }
  const initialVariablesText = _.filter([serializeVariables("statementVariables", inference.variableDefinitions.statements), serializeVariables("termVariables", inference.variableDefinitions.terms)]).join("\n");

  return <Page breadcrumbs={<Breadcrumbs links={[bookLink, chapterLink, {title: inference.name, url}]}/>}>
    <NavLinks previous={previous} next={next}/>
    <h3 className="text-center mb-0">
      {title}: <InlineTextEditor text={inference.name} callback={updateName}/>
      {buttons && <span className="float-right">{buttons}</span>}
    </h3>
    <Monospace className="text-center mb-1">{inference.id}</Monospace>
    {
      editing ?
        <>
          <Button variant="primary" size="sm" className="float-right ml-1 mb-1" onClick={() => setEditing(false)}>Cancel</Button>
          <ErrorAlert error={error} setError={setError} />
          <EditableProperty label="Variables" initialValue={initialVariablesText} onSave={updateVariables} onError={setError} inputType={InputWithShorthandReplacement} inputProps={{as: "textarea"}} />
          <EditableProperty label="Premises" initialValue={_.map(inference.premises, p => p.serializeNicely(boundVariableLists, displaySettings.variableDefinitions)).join("\n")} onSave={updatePremises} onError={setError} inputType={InputWithShorthandReplacement} inputProps={{as: "textarea"}} />
          <EditableProperty label="Conclusion" initialValue={inference.conclusion.serializeNicely(boundVariableLists, displaySettings.variableDefinitions)} onSave={updateConclusion} onError={setError} inputType={InputWithShorthandReplacement} />
          {ignored !== undefined && <Form.Check type="checkbox"
                                                id="inference-ignored"
                                                className="mb-2"
                                                label="Ignored (hide from proving functionality)"
                                                checked={ignored}
                                                onChange={(e: React.ChangeEvent<HTMLInputElement>) => updateIgnored(e.target.checked)}/>}
        </> :
        <>
          {editable && <Button variant="primary" size="sm" className="float-right ml-1" onClick={() => setEditing(true)}>Edit</Button>}
          <InferenceSummary createPremiseElement={createPremiseElement} inference={inference}/>
        </>
    }
    {children}
    <Usages usages={usages}/>
  </Page>;
}
