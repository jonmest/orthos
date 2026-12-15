function intDiv(a: number, b: number): number {
  const q = Math.trunc(a / b);
  const rem = a % b;
  return rem < 0 ? (b > 0 ? q - 1 : q + 1) : q;
}
