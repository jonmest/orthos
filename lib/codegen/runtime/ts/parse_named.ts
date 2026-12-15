function parseNamedField<B, T, E>(
  base: FieldParser<B, E>,
  of: (value: B) => { readonly ok: true; readonly value: T } | { readonly ok: false },
  expected: string,
): FieldParser<T, FieldError> {
  return (value, field, errors) => {
    const b = base(value, field, []);
    const r = b === undefined ? undefined : of(b);
    return r !== undefined && r.ok ? r.value : badField(field, expected, errors);
  };
}
