function parseIntField(value: unknown, field: string, errors: ErrorSink<FieldError>): number | undefined {
  if (typeof value === "number" && Number.isSafeInteger(value)) return value;
  if (typeof value === "string" && decimalPattern.test(value)) {
    const n = Number(value);
    if (Number.isSafeInteger(n)) return n;
  }
  return badField(field, "Int", errors);
}
