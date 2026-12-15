function intMod(a: number, b: number): number {
  const rem = a % b;
  return rem < 0 ? rem + (b < 0 ? -b : b) : rem;
}
