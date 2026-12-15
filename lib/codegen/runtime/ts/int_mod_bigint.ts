function intMod(a: bigint, b: bigint): bigint {
  const rem = a % b;
  return rem < 0n ? rem + (b < 0n ? -b : b) : rem;
}
