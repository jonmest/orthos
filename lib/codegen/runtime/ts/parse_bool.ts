function parseBoolField(value: unknown, field: string, errors: ErrorSink<FieldError>): boolean | undefined {
  return typeof value === "boolean" ? value : badField(field, "Bool", errors);
}
