function parseMapField<K extends string, V, EK, EV>(
  key: FieldParser<K, EK>,
  element: FieldParser<V, EV>,
  expected: string,
): FieldParser<Readonly<Record<K, V>>, EK | EV | FieldError> {
  return (value, field, errors) => {
    if (!isRecord(value)) return badField(field, expected, errors);
    const out: Partial<Record<K, V>> = {};
    let ok = true;
    for (const [rawKey, item] of Object.entries(value)) {
      const k = key(rawKey, `${field}[${rawKey}]`, errors);
      const v = element(item, `${field}[${rawKey}]`, errors);
      if (k === undefined || v === undefined) ok = false;
      else out[k] = v;
    }
    return ok ? (out as Record<K, V>) : undefined;
  };
}
