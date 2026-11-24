import React from "react";
import Usages, {ChapterUsages} from "./Usages";

export type QualifiedInferenceIds = {
  description: string
  constructionInferenceId: string
  deconstructionInferenceId: string
}

type QualifiedDefinitionUsagesProps = {
  usages: ChapterUsages[]
  qualifiedInferences?: QualifiedInferenceIds[]
}

// Usages of the construction and deconstruction inferences generated for a definition restated in terms of a qualifier
export default function QualifiedDefinitionUsages({usages, qualifiedInferences}: QualifiedDefinitionUsagesProps) {
  return <>
    {(qualifiedInferences || []).map(({description, constructionInferenceId, deconstructionInferenceId}) =>
      <React.Fragment key={constructionInferenceId}>
        <Usages.ForInference usages={usages} inferenceId={constructionInferenceId} title={`Construction ${description}`} />
        <Usages.ForInference usages={usages} inferenceId={deconstructionInferenceId} title={`Deconstruction ${description}`} />
      </React.Fragment>
    )}
  </>;
}
