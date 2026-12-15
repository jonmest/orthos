function itf(value: unknown): unknown {
  if (typeof value === "bigint") return { "#bigint": value.toString() };
  if (Array.isArray(value)) return value.map(itf);
  if (value !== null && typeof value === "object") {
    return Object.fromEntries(
      Object.entries(value).map(([k, v]) => [k, itf(v)])
    );
  }
  return value;
}
