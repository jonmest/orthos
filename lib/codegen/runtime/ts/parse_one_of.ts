function parseOneOf<T extends string>(values: readonly T[], expected: string): FieldParser<T> {
  return (value, field, errors) =>
    values.find((v) => v === value) ?? badField(field, expected, errors);
}
