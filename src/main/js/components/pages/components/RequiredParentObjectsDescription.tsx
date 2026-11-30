import React from "react";
import {SimpleVariableDefinition} from "../../definitions/DefinitionParts";
import {joinAsList} from "../../helpers/reactFunctions";

type RequiredParentObjectsDescriptionProps = {
  requiredObjects: { name: string, mainVariableDefinition: SimpleVariableDefinition }[]
}

// The objects that a definition requires its parent to have, e.g. "with identity e"
export default function RequiredParentObjectsDescription({requiredObjects}: RequiredParentObjectsDescriptionProps) {
  return requiredObjects.length ?
    <>with {joinAsList(requiredObjects.map(o => o.name + " " + o.mainVariableDefinition.name))}</> :
    null;
}
