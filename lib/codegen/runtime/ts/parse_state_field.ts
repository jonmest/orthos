function parseStateField<T extends string>(values: readonly T[]): FieldParser<T, EventError> {
  return (value, field, errors) => {
    const found = values.find((v) => v === value);
    if (found === undefined) {
      errors.push({ kind: "unknown-state", field, value });
    }
    return found;
  };
}
