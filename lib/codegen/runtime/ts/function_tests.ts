export interface FunctionTestOptions {
  readonly seeds?: number;
  readonly samplesPerSeed?: number;
}

export interface FunctionTestSummary {
  readonly boundary: number;
  readonly fuzzed: number;
  readonly skipped: number;
}
