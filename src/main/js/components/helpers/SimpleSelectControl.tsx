import React from "react";
import Form from "react-bootstrap/Form";

type SimpleSelectControlProps = {
  value: string
  options: string[]
  onChange: (newValue: string) => void
  readOnly?: boolean
}

// Select elements don't support readOnly, so it's implemented by disabling them
export default React.forwardRef<HTMLSelectElement, SimpleSelectControlProps>(function SimpleSelectControl({value, options, onChange, readOnly}, ref) {
  return <Form.Control as="select" ref={ref as any} value={value} disabled={readOnly} onChange={(e: React.ChangeEvent<any>) => onChange(e.target.value)}>
    {options.map(option => <option key={option}>{option}</option>)}
  </Form.Control>;
});
