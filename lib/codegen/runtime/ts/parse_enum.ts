function parseEnumField<T extends string>(values: readonly T[], enumName: string): FieldParser<T, EventError> {
  return (value, field, errors) => {
    const found = values.find((v) => v === value);
    if (found === undefined) {
      errors.push({ kind: "unknown-enum", field, enum: enumName, value });
    }
    return found;
  };
}
