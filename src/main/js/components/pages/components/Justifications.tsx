import React from "react";
import {formatHtml} from "../../helpers/Formatter";
import {joinAsList} from "../../helpers/reactFunctions";
import Monospace from "../../Monospace";

type JustificationsProps = {
  justifications?: { url: string, title: string, isComplete: boolean }[]
}

// Links to the inferences that justify a definition, struck through if not completely proved
export default function Justifications({justifications}: JustificationsProps) {
  return justifications?.length ?
    <div className="mt-2">
      Justified by {joinAsList(justifications.map(({url, title, isComplete}, index) =>
        <Monospace.Link key={index} href={url} style={{textDecoration: isComplete ? undefined : "line-through"}}>{formatHtml(title)}</Monospace.Link>))}.
    </div> :
    null;
}
