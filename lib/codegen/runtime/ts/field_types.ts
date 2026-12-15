type FieldError =
  | { readonly kind: "missing-field"; readonly field: string }
  | { readonly kind: "bad-field"; readonly field: string; readonly expected: string };

type ErrorSink<E> = { push(error: E): void };

type FieldParser<T, E = FieldError> = (
  value: unknown,
  field: string,
  errors: ErrorSink<E>,
) => T | undefined;

function badField(field: string, expected: string, errors: ErrorSink<FieldError>): undefined {
  errors.push({ kind: "bad-field", field, expected });
  return undefined;
}

function readField<T, E>(
  record: Readonly<Record<string, unknown>>,
  key: string,
  errors: ErrorSink<E> & ErrorSink<FieldError>,
  parse: FieldParser<T, E>,
  field: string = key,
): T | undefined {
  if (!hasOwn(record, key)) {
    errors.push({ kind: "missing-field", field });
    return undefined;
  }
  return parse(record[key], field, errors);
}
