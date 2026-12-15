# Generate a Pure Core and Wire Your App Shell

Once your spec passes `orthos lint`, compile it into a pure, dependency-free module and connect it to your database, HTTP handlers, and queues.

---

## Step 1: Generate the core

Choose your target language (`ts`, `rust`, or `ocaml`) and write the output to a file:

```bash
# TypeScript
orthos gen escrow.orthos --target ts -o src/generated/escrow.ts

# TypeScript + property tests (writes escrow.ts and escrow.prop.test.ts)
orthos gen escrow.orthos --target ts -o src/generated/escrow.ts --with-tests

# Rust
orthos gen escrow.orthos --target rust -o src/generated/escrow.rs

# OCaml
orthos gen escrow.orthos --target ocaml -o lib/generated/escrow.ml
```

`orthos gen` refuses to generate code if the spec has lint errors. Treat the generated file as a build artifact: do not edit it by hand, and exclude it from your formatter.

For a TypeScript frontend, `--ts-number`, `--ts-camel-case` and `--out-dir` give `number` instead of `bigint`, `lowerCamelCase` properties, and a core in its own file apart from the codec:

```bash
orthos gen checkout.orthos --target ts --ts-number --ts-camel-case --out-dir src/generated/checkout
```

See [Fitting a TypeScript project](../reference/generated-code.md#fitting-a-typescript-project).

---

## Step 2: Wire the shell around `create`, `restore`, `step`, and `encode`

Every request or message handler follows the same four-step pattern:

1. **Load** the persisted record from your database and pass it to `restore` (or call `create` for a brand-new entity).
2. **Step** the state machine with the incoming event: `step(state, event)`.
3. **Branch on the outcome**: `transitioned`, `rejected`, `ignored`, or `unhandled`.
4. **Execute commands in order** when `outcome === "transitioned"`, starting with the persistence command (`encode(result.state)`).

### TypeScript example

```ts
import {
  create,
  step,
  encode,
  restore,
  type EscrowCommand,
  type EscrowEvent,
} from "./generated/escrow.ts";

export async function handleEscrowEvent(
  id: string,
  event: EscrowEvent,
  deps: {
    loadRow: (id: string) => Promise<unknown>;
    saveRow: (id: string, data: unknown) => Promise<void>;
    transferToSeller: (id: string) => Promise<void>;
    refundBuyer: (id: string) => Promise<void>;
    reserveFunds: (id: string) => Promise<void>;
    emitAuditLog: (id: string, rule: string) => Promise<void>;
    notifyDispute: (id: string) => Promise<void>;
  }
) {
  const raw = await deps.loadRow(id);
  const restored = restore(raw);
  if (!restored.ok) {
    throw new Error(`Corrupt persisted state for ${id}: ${JSON.stringify(restored.errors)}`);
  }

  const res = step(restored.state, event);

  switch (res.outcome) {
    case "rejected":
      return { status: 400, error: res.reason, rule: res.rule };
    case "ignored":
      return { status: 200, note: res.reason, rule: res.rule };
    case "unhandled":
      return { status: 409, error: `Event ${event.tag} not handled in ${res.state.tag}` };
    case "transitioned":
      for (const cmd of res.commands) {
        await executeCommand(id, res.rule, cmd, deps);
      }
      return { status: 200, state: res.state.tag, rule: res.rule };
  }
}

async function executeCommand(
  id: string,
  rule: string,
  cmd: EscrowCommand,
  deps: {
    saveRow: (id: string, data: unknown) => Promise<void>;
    transferToSeller: (id: string) => Promise<void>;
    refundBuyer: (id: string) => Promise<void>;
    reserveFunds: (id: string) => Promise<void>;
    emitAuditLog: (id: string, rule: string) => Promise<void>;
    notifyDispute: (id: string) => Promise<void>;
  }
) {
  switch (cmd.tag) {
    case "PersistState":
      await deps.saveRow(id, encode(cmd.state));
      break;
    case "TransferToSeller":
      await deps.transferToSeller(id);
      break;
    case "RefundBuyer":
      await deps.refundBuyer(id);
      break;
    case "ReserveFunds":
      await deps.reserveFunds(id);
      break;
    case "EmitAuditLog":
      await deps.emitAuditLog(id, rule);
      break;
    case "NotifyDispute":
      await deps.notifyDispute(id);
      break;
  }
}
```

### Rust and OCaml shells

The pattern is identical in Rust and OCaml:

- **Rust:** Call `create(EscrowInit { ... })` or `restore(raw)` (returns `Result<EscrowState, Vec<RestoreError>>`), then `step(&state, event)` which returns `EscrowOutcome::{Transitioned, Rejected, Ignored, Unhandled}`. Because the generated Rust module has zero external dependencies, `encode` returns a plain `Persisted` struct with `EscrowRaw` that you serialize with `serde` or your preferred JSON crate.
- **OCaml:** Call `create ~amount:...` or `restore raw` (returns `(state, restore_error list) result`), then `step state event` which returns `Transitioned | Rejected | Ignored | Unhandled`. `encode` returns a `Persisted.t` record that your shell serializes with `Yojson` or another library.

---

## Step 3: Handle persistence and crash safety properly

1. **Always execute commands in the exact order `step` returns them.** If your spec marks `PersistState persists` and `TransferToSeller irreversible`, Orthos has already verified that `PersistState` comes first.
2. **Use an outbox for commands after `PersistState`.** If your process crashes *after* saving the new state and *before* calling a downstream API, saving the follow-up commands in a transactional outbox table alongside `encode(cmd.state)` ensures a worker will retry them with an idempotency key.
3. **Never bypass `step`.** Do not write direct `UPDATE orders SET status = ...` queries in admin scripts or cron jobs. Route every state change through `step` so the spec's guarantees hold in production.

---

## Step 4: Run the generated property tests (TypeScript)

If you passed `--with-tests`, run the generated property test file to fuzz your generated core against every invariant and forbidden-emission rule in the spec:

```bash
orthos gen escrow.orthos --target ts -o src/generated/escrow.ts --with-tests
```

You can also generate a seeded deterministic simulator with `--target ts-sim` to produce ITF execution traces for `orthos verify`. See [Verify Your Running App Against a Spec](verify-traces.md).
