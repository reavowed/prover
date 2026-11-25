import React, {useRef, useState} from "react";
import Form from "react-bootstrap/Form";
import PrettifiedAutosuggest from "./PrettifiedAutosuggest";

export default function PrettifiedAutosuggestOnIndividualWords({value, onChange, getSuggestions, replaceCompletedWord, inputProps}) {
  const ref = useRef(null);
  const [suggestions, setSuggestions] = useState([]);
  const keyUpToSwallow = useRef(null);

  function replaceCompletedWordIfApplicable(text, selectionPosition, requireWhitespace) {
    const initialText = text.substring(0, selectionPosition);
    const finalText = text.substring(selectionPosition);
    const match = initialText.match(new RegExp('(^|\\s)([^\\s]+)' + (requireWhitespace ? '(\\s$)' : '$')));
    const replacedInitialText = (match && replaceCompletedWord) ?
      (initialText.substring(0, match.index + match[1].length) + replaceCompletedWord(match[2]) + initialText.substring(match.index + match[1].length + match[2].length)) :
      initialText;
    const replacedText = replacedInitialText + finalText;
    return [replacedText, replacedInitialText.length];
  }

  function onInnerChange(event) {
    const [newText, newSelectionStart] = replaceCompletedWordIfApplicable(ref.current.input.value, ref.current.input.selectionStart, true);
    const callback = () => ref.current.input.setSelectionRange(newSelectionStart, newSelectionStart);
    return onChange(newText, callback);
  }

  function onBlur() {
    const [newText, ] = replaceCompletedWordIfApplicable(ref.current.input.value, ref.current.input.value.length, false);
    return onChange(newText);
  }

  function getInputContents() {
    const text = ref.current.input.value;
    const selectionPosition = ref.current.input.selectionStart;
    const initialText = text.substring(0, selectionPosition);
    const finalText = text.substring(selectionPosition);
    return [initialText, finalText];
  }
  function splitLastWord(text) {
    const match = text.match(new RegExp('(^|\\s)([^\\s]*)$'));
    if (match) {
      return [text.substring(0, match.index + match[1].length), match[2]];
    } else {
      return [text, null];
    }
  }
  function replaceInputInitialText(f) {
    const [initialText, finalText] = getInputContents();
    const newInitialText = f(initialText);
    const newText = newInitialText + finalText;
    const newSelectionStart = newInitialText.length;
    const callback = () => ref.current.input.setSelectionRange(newSelectionStart, newSelectionStart);
    return onChange(newText, callback);
  }
  function replaceLastWord(newWord) {
    replaceInputInitialText(initialText => {
      const [preceding,] = splitLastWord(initialText);
      return preceding + newWord;
    });
  }

  function onSuggestionsFetchRequested() {
    const [initialText, ] = getInputContents();
    const [, lastWord] = splitLastWord(initialText);
    setSuggestions(getSuggestions(lastWord));
  }
  function onSuggestionsClearRequested() {
    setSuggestions([]);
  }
  function selectSuggestion(suggestion) {
    replaceLastWord(suggestion);
    // Clear the suggestions so that react-autosuggest (with highlightFirstSuggestion) doesn't keep a hidden
    // suggestion highlighted, which would make the next Enter re-select it instead of submitting.
    setSuggestions([]);
  }
  function onSuggestionSelected(event, {suggestion, method}) {
    selectSuggestion(suggestion);
    if (method === "enter") {
      keyUpToSwallow.current = "Enter";
    }
    event.preventDefault();
    event.stopPropagation();
  }
  function onKeyDown(event) {
    const autosuggest = ref.current;
    if (event.key === "Tab" && !event.shiftKey && !event.isDefaultPrevented() &&
      autosuggest && autosuggest.state.isFocused && !autosuggest.state.isCollapsed && suggestions.length > 0) {
      const highlightedSuggestion = autosuggest.getHighlightedSuggestion();
      if (highlightedSuggestion != null) {
        selectSuggestion(highlightedSuggestion);
        autosuggest.closeSuggestions();
        keyUpToSwallow.current = "Tab";
        event.preventDefault();
        event.stopPropagation();
        return;
      }
    }
    inputProps?.onKeyDown && inputProps.onKeyDown(event);
  }
  function onKeyUp(event) {
    // Callers that submit on Enter keyup shouldn't see the keyup from an Enter that selected a suggestion
    if (keyUpToSwallow.current && event.key === keyUpToSwallow.current) {
      keyUpToSwallow.current = null;
      event.preventDefault();
      event.stopPropagation();
      return;
    }
    keyUpToSwallow.current = null;
    inputProps?.onKeyUp && inputProps.onKeyUp(event);
  }
  function renderInputComponent(inputProps) {
    return <Form.Control {...inputProps}/>
  }

  return <PrettifiedAutosuggest ref={ref}
                                suggestions={suggestions}
                                highlightFirstSuggestion
                                onSuggestionsFetchRequested={onSuggestionsFetchRequested}
                                onSuggestionsClearRequested={onSuggestionsClearRequested}
                                onSuggestionSelected={onSuggestionSelected}
                                renderInputComponent={renderInputComponent}
                                getSuggestionValue={x => x}
                                inputProps={{...inputProps, value: value, onChange: onInnerChange, onBlur, onKeyDown, onKeyUp}}  />;
};
