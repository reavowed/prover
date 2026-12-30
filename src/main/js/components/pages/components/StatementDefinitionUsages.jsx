import React from "react";
import Usages from "./Usages";

export default function StatementDefinitionUsages({usages, statementDefinition}) {
  return <>
    {statementDefinition.constructionInference && <Usages.ForInference usages={usages} inferenceId={statementDefinition.constructionInference.id} title="Construction" />}
    {statementDefinition.deconstructionInference && <Usages.ForInference usages={usages} inferenceId={statementDefinition.deconstructionInference.id} title="Deconstruction" />}
  </>;
}
