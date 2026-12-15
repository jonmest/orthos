function parseStringField(value: unknown, field: string, errors: ErrorSink<FieldError>): string | undefined {
  return typeof value === "string" ? value : badField(field, "String", errors);
}
