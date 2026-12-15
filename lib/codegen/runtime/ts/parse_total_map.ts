function parseTotalMapField<K extends string, V, EK, EV>(
  keys: readonly K[],
  keyParser: FieldParser<K, EK>,
  element: FieldParser<V, EV>,
  expected: string,
): FieldParser<Readonly<Record<K, V>>, EK | EV | FieldError> {
  return (value, field, errors) => {
    if (!isRecord(value)) return badField(field, expected, errors);
    const parsed = parseMapField(keyParser, element, expected)(value, field, errors);
    const missing = keys.filter((k) => !hasOwn(value, k));
    for (const k of missing) errors.push({ kind: "missing-field", field: `${field}[${k}]` });
    return missing.length === 0 ? parsed : undefined;
  };
}
