function parseIntField(value: unknown, field: string, errors: ErrorSink<FieldError>): bigint | undefined {
  if (typeof value === "bigint") return value;
  if (typeof value === "number" && Number.isSafeInteger(value)) return BigInt(value);
  if (typeof value === "string" && decimalPattern.test(value)) return BigInt(value);
  return badField(field, "Int", errors);
}
