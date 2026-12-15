function parseSetField<T, E>(
  element: FieldParser<T, E>,
  expected: string,
): FieldParser<readonly T[], E | FieldError> {
  return (value, field, errors) => {
    if (!Array.isArray(value)) return badField(field, expected, errors);
    const out: T[] = [];
    let ok = true;
    value.forEach((item: unknown, i: number) => {
      const parsed = element(item, `${field}[${i}]`, errors);
      if (parsed === undefined) ok = false;
      else if (out.includes(parsed)) {
        ok = false;
        badField(`${field}[${i}]`, `${expected} without duplicates`, errors);
      } else out.push(parsed);
    });
    return ok ? out : undefined;
  };
}
