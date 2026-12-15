# Introduction

**Orthos** is a tool for designing, verifying, and generating stateful business logic — the kind of lifecycle code that lives in payments, orders, subscriptions, onboarding flows, and distributed workflows.

Instead of scattering status checks across HTTP handlers, webhook consumers, background workers, and database migrations, you write one short, readable specification (`.orthos` file) that states:

- what states an entity can be in and what data it holds,
- what rules must *always* hold (and what side effects are forbidden in each state),
- what events can happen and what commands the system emits in response.

Orthos checks your spec **before you write application code**, catching contradictions, overlapping rules, unhandled inputs, deadlocks, duplicate-delivery bugs, crash/persistence ordering bugs, out-of-order reply races, and leaked resources — with concrete examples showing how each bug happens. Once the spec is clean, Orthos generates a dependency-free, typed pure core in **TypeScript**, **Rust**, or **OCaml** that your application shell calls.

## What Orthos does for you

1. **Catches lifecycle bugs at design time.** A single `orthos lint` run checks every rule, searches event sequences from valid starting states, and proves safety rules hold across *all* possible sequences of events — not just the test cases you remembered to write.
2. **Generates a locked pure core.** `orthos gen` compiles your spec into a pure `step(state, event)` function plus `create`, `encode`, and `restore`. The core does zero I/O; it returns typed commands for your shell (database, HTTP, queues) to execute.
3. **Keeps specs and code in sync over time.** Use `orthos doc --as review` for human sign-off, `orthos diff` to see behavioral changes in pull requests, `orthos lock` to prevent accidental rule weakening (especially by AI coding agents), `orthos verify` to replay production or test traces against the spec, and `orthos migrate check` to prove production state migrations are safe.

## Key concepts (no formal-methods background required)

You will see three format names across these docs:

- **EARS (`.orthos`)** — *Easy Approach to Requirements Syntax*. Originally created by Rolls-Royce engineers (Alistair Mavin et al.) to make aerospace requirements unambiguous without turning them into dense math. Every rule follows one of a few plain-English sentence templates:
  - **Always true:** `The system shall have amount >= 0.`
  - **True in a state:** `While in Settled, the system shall have captured_amount > 0.`
  - **On an event:** `When Capture(n) occurs, if status == Authorized, the system shall transition to Settled ...`
  Orthos uses a typed dialect of EARS so humans (engineers, PMs, reviewers) can read the spec like prose while Orthos can still parse and check every rule automatically.
- **ITF (`.itf.json`)** — *Informal Trace Format*, a simple JSON schema for recording a sequence of states (`#meta` + `states: [...]`). Both Orthos's generated simulators and your own production/test shell can emit `.itf.json` traces for `orthos verify` to check against your spec.

## How these docs are organized

This documentation follows the [Diátaxis](https://diataxis.fr/) framework. Pick the section that matches what you need right now:

| Section | Best when you want to… | Start here |
| --- | --- | --- |
| **Tutorials** | Learn Orthos hands-on from scratch with a guided walkthrough. | [Build Your First Spec](tutorials/first-spec.md) |
| **How-to Guides** | Solve a specific task (fix lint findings, wire up a shell, verify traces, migrate a spec, configure AI agents). | [Read and Fix `orthos lint` Findings](how-to/lint-and-fix.md) |
| **Reference** | Look up exact CLI flags, `.orthos` syntax, finding kinds, or generated APIs. | [CLI Reference](reference/cli.md) |
| **Explanation** | Understand *why* Orthos is designed this way and how its checks work under the hood. | [Why a Pure Core and an I/O Shell?](explanation/pure-core-shell.md) |
| **Internals** | Onboard to the Orthos OCaml codebase: package map, Z3 engine, codegen, LSP/MCP, and tests. | [Architecture & Package Map](internals/architecture.md) |

## Prerequisites

- Build Orthos from the repository with `dune build` (the binary is `_build/default/bin/main.exe`, or install it onto your `PATH` as `orthos`).
- Optional: Node.js / TypeScript, Rust, or OCaml for compiling and running the generated core in your language of choice.
