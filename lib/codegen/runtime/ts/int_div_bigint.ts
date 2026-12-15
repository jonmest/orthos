function intDiv(a: bigint, b: bigint): bigint {
  const q = a / b;
  const rem = a % b;
  return rem < 0n ? (b > 0n ? q - 1n : q + 1n) : q;
}
