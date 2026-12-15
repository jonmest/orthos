function randomFnInt(rng: () => number): bigint {
  const r = rng();
  if (r < 0.4) return BigInt(Math.floor(rng() * 21) - 10);
  if (r < 0.8) return BigInt(Math.floor(rng() * 201) - 100);
  return BigInt(Math.floor(rng() * 2001) - 1000);
}
