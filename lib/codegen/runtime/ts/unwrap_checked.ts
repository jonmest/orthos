/** The value of a result lint proved ok (`range-violation`). */
function unwrapChecked<T>(
  result: { readonly ok: true; readonly value: T } | { readonly ok: false; readonly expected: string },
): T {
  if (!result.ok) {
    throw new Error(`a value outside ${result.expected}: the spec's lint reports range-violation`);
  }
  return result.value;
}
