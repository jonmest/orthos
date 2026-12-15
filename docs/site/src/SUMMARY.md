# Summary

[Introduction](introduction.md)

# Tutorials

- [Build Your First Spec](tutorials/first-spec.md)
- [Model a Distributed Order Saga](tutorials/order-saga.md)

# How-to Guides

- [Read and Fix `orthos lint` Findings](how-to/lint-and-fix.md)
- [Generate a Pure Core and Wire Your App Shell](how-to/generate-and-integrate.md)
- [Verify Your Running App Against a Spec](how-to/verify-traces.md)
- [Review Specs, Diffs, and Locked Rules](how-to/review-and-diff.md)
- [Safely Evolve a Spec in Production](how-to/evolve-and-migrate.md)
- [Use Orthos with AI Coding Agents](how-to/ai-agents.md)
- [Use Orthos in Your Editor (LSP)](how-to/editor-support.md)

# Reference

- [CLI Reference](reference/cli.md)
- [Spec Language (`.orthos`)](reference/spec-language.md)
- [Checks, Findings, and Evidence](reference/checks.md)
- [Generated Code Reference](reference/generated-code.md)

# Explanation

- [Why a Pure Core and an I/O Shell?](explanation/pure-core-shell.md)
- [The Spec as Your Review Surface](explanation/spec-as-review-surface.md)
- [How Orthos Verifies Your Spec](explanation/how-verification-works.md)
- [Catching Distributed Bugs at Design Time](explanation/distributed-guarantees.md)

# Internals (Developer Guide)

- [Architecture & Package Map](internals/architecture.md)
- [Front-End (`lib/ears`)](internals/frontend.md)
- [Verification Engine (`lib/smt` & `lib/lint`)](internals/verification-engine.md)
- [Diff, Migrations, and Multi-Machine Systems](internals/composition-and-evolution.md)
- [Codegen, Traces, LSP, MCP, and CLI](internals/codegen-and-tooling.md)
- [Testing Strategy & Extending Orthos](internals/testing-and-contributing.md)
