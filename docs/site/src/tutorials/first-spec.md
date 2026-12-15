# Build Your First Spec

In this tutorial you will write a small payment workflow in Orthos, intentionally introduce a realistic bug so you can see `orthos lint` catch it, fix the bug, generate a pure TypeScript core, and run it.

By the end, you will have gone through the full loop: **spec → lint → fix → generate → run**.

---

## Step 1: Write a small payment spec

Create a file called `payment.orthos` with the following content:

```text
domain Payment {
  entity Payment {
    amount: Int
  }
  states { Pending, Authorized, Captured, Refunded }
  initial Pending where amount > 0
  terminal Refunded
  events {
    Authorize,
    Capture(req_amount: Int),
    Refund
  }
  commands {
    PersistState persists,
    ChargeCard irreversible,
    IssueRefund irreversible,
    NotifySettlement
  }
}

// Rules that must always hold
[PAY-01] Every Payment shall have amount > 0.
[PAY-02] While in Pending, a Payment shall not emit ChargeCard, NotifySettlement.

// Transitions
[PAY-03] When Authorize occurs,
         if status == Pending,
         the system shall transition to Authorized
         and emit PersistState.

[PAY-04] When Capture(req_amount: Int) occurs,
         if status == Authorized and req_amount == amount,
         the system shall transition to Captured
         and emit ChargeCard, PersistState, NotifySettlement.

[PAY-05] When Refund occurs,
         if status == Captured,
         the system shall transition to Refunded
         and emit PersistState, IssueRefund.
```

Look closely at `[PAY-04]` — there are two subtle bugs hiding in this spec already. Let's let Orthos find them.

---

## Step 2: Run `orthos lint` and read the findings

Run:

```bash
orthos lint payment.orthos
```

Orthos checks every rule and searches event paths from valid initial states. It immediately flags two things:

1. **A crash-ordering bug (`effect-before-persist`) on `[PAY-04]`:** `ChargeCard` is marked `irreversible`, but `[PAY-04]` emits it *before* `PersistState`. If your server crashes right after charging the card and before saving the new state, a retry will see `status == Authorized` and charge the customer a second time.
2. **A coverage gap (`coverage-gap`) on `Capture` in `Authorized`:** `[PAY-04]` only handles `req_amount == amount`. What happens if a caller sends the wrong amount? Orthos gives you a concrete example (`amount = 1, req_amount = 0`) where no rule matches.

Notice that Orthos caught both bugs before you wrote a single line of TypeScript, Rust, or OCaml.

---

## Step 3: Fix both findings

Update `payment.orthos` to:

1. Emit `PersistState` *before* `ChargeCard` in `[PAY-04]`.
2. Explicitly reject mismatched capture amounts in a new rule `[PAY-06]`.

```text
[PAY-04] When Capture(req_amount: Int) occurs,
         if status == Authorized and req_amount == amount,
         the system shall transition to Captured
         and emit PersistState, ChargeCard, NotifySettlement.

[PAY-06] When Capture(req_amount: Int) occurs,
         if status == Authorized and req_amount != amount,
         the system shall reject with "capture must match the authorized amount".
```

Re-run `orthos lint payment.orthos`:

```text
OK: Payment (6 rules verified consistent; 2 safety rules proved for all reachable states)
```

Notice the last line: **2 safety rules proved for all reachable states**. That means Orthos didn't just test a few examples — it proved that `[PAY-01]` and `[PAY-02]` hold no matter what sequence of events arrives, of any length.

---

## Step 4: Generate the pure core

Now compile `payment.orthos` into a dependency-free TypeScript module (you can also pass `--target rust` or `--target ocaml`):

```bash
orthos gen payment.orthos --target ts -o ./payment.ts
```

To also generate a property-test suite alongside the core, add `--with-tests`:

```bash
orthos gen payment.orthos --target ts -o ./payment.ts --with-tests
```

Open `payment.ts`. You will see:

- `PaymentState`, `PaymentEvent`, and `PaymentCommand` discriminated unions,
- `create(init)` to construct a validated initial state,
- `step(state, event)` returning a `PaymentStepResult` with one of four explicit outcomes: `"transitioned"`, `"rejected"`, `"ignored"`, or `"unhandled"`,
- `encode(state)` and `restore(raw)` for safe JSON persistence.

You never edit `payment.ts` by hand — it is a build artifact generated from `payment.orthos`.

---

## Step 5: Call the generated core from your app

Create a small script `demo.ts` that imports `payment.ts`:

```ts
import { create, step, encode, restore } from "./payment.ts";

// 1. Create a valid starting state
const created = create({ amount: 5000n });
if (!created.ok) {
  throw new Error(`Invalid payment: ${JSON.stringify(created.errors)}`);
}
let state = created.state;

// 2. Authorize
const auth = step(state, { tag: "Authorize" });
if (auth.outcome === "transitioned") {
  console.log(`Rule ${auth.rule} -> ${auth.state.tag}`, auth.commands);
  state = auth.state;
}

// 3. Try capturing the wrong amount -> explicitly rejected with your spec's reason
const badCapture = step(state, { tag: "Capture", req_amount: 4999n });
console.log(badCapture);
// { outcome: "rejected", rule: "PAY-06", reason: "capture must match the authorized amount", state: ... }

// 4. Capture the right amount -> returns commands in safe order
const goodCapture = step(state, { tag: "Capture", req_amount: 5000n });
if (goodCapture.outcome === "transitioned") {
  console.log(`Rule ${goodCapture.rule} -> ${goodCapture.state.tag}`, goodCapture.commands);
  // commands: [PersistState, ChargeCard, NotifySettlement]
  state = goodCapture.state;
}

// 5. Persist and restore safely
const saved = encode(state);
const loaded = restore(saved);
console.log("Restored:", loaded.ok ? loaded.state.tag : loaded.errors);
```

Run it with Node.js (v22.6+ supports running `.ts` directly, or use `tsx`/`ts-node`):

```bash
node demo.ts
```

Your application shell only has to:

1. load the entity via `restore`,
2. call `step(state, event)`,
3. execute the returned `commands` in order (starting with saving the state).

---

## What's next

- Walk through a realistic multi-step distributed workflow in [Model a Distributed Order Saga](order-saga.md).
- Learn how to fix other kinds of lint findings in [Read and Fix `orthos lint` Findings](../how-to/lint-and-fix.md).
- Explore the full `.orthos` grammar in [Spec Language Reference](../reference/spec-language.md).
