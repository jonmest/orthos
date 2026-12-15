function parseIntKey(value: unknown, field: string, errors: ErrorSink<FieldError>): string | undefined {
  return typeof value === "string" && decimalPattern.test(value)
    ? value
    : badField(field, "Int", errors);
}
