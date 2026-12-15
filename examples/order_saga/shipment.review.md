# Shipment — review

**17 rules · 6 safety rules proved for all reachable states · 0 errors · 0 warnings · 2 notes**

## Findings

No errors or warnings.

<details>
<summary>2 notes</summary>

- **note** `missing-timeout` `SHP-08`: waiting state InTransit (entered after emitting DispatchCarrier) has no timeout handler: add a TimerFired or `timeout` event transition, or mark `waits indefinitely InTransit`
- **note** `missing-timeout` `SHP-10`: waiting state DeliveryFailed (entered after emitting ScheduleRedelivery) has no timeout handler: add a TimerFired or `timeout` event transition, or mark `waits indefinitely DeliveryFailed`

</details>

## Rules

Each transition rule has one example found by the solver: the event with its params, the resulting state and the commands emitted. Its start state is reached from the initial state unless marked "(satisfies invariants)".

### PendingLabel

- **SHP-05** `While in PendingLabel, a Shipment shall not emit NotifyDelivered, DispatchCarrier.` — *proved for all reachable states*
- **SHP-07** `When GenerateLabel(carrier_name: String, tracking: String) occurs, if status == PendingLabel and carrier_name != "" and tracking != "", the system shall transition to LabelCreated and set carrier = carrier_name, tracking_number = tracking and emit PrintShippingLabel(carrier_name, tracking).`
  - e.g. `PendingLabel, carrier = "", tracking_number = "" → GenerateLabel(carrier_name = "0", tracking = "0") → LabelCreated (carrier = "0", tracking_number = "0"); emits PrintShippingLabel("0", "0")`
- **SHP-13** `When GenerateLabel(carrier_name: String, tracking: String) occurs, if status == PendingLabel and (carrier_name == "" or tracking == ""), the system shall reject with "a label needs a carrier and a tracking number".`

### LabelCreated

- **SHP-02** `While in LabelCreated, Shipment shall have carrier != "" and tracking_number != "".` — *proved for all reachable states*
- **SHP-08** `When HandOffToCarrier() occurs, if status == LabelCreated and carrier != "" and tracking_number != "", the system shall transition to InTransit and emit DispatchCarrier(carrier, tracking_number).`
  - e.g. `LabelCreated, carrier = "0", tracking_number = "0" → HandOffToCarrier → InTransit; emits DispatchCarrier("0", "0")`

### InTransit

- **SHP-03** `While in InTransit, Shipment shall have carrier != "" and tracking_number != "".` — *proved for all reachable states*
- **SHP-09** `When ConfirmDelivery() occurs, if status == InTransit and carrier != "" and tracking_number != "", the system shall transition to Delivered and emit NotifyDelivered(tracking_number).`
  - e.g. `InTransit, carrier = "0", tracking_number = "0" → ConfirmDelivery → Delivered; emits NotifyDelivered("0")`
- **SHP-10** `When DeliveryAttemptFailed() occurs, if status == InTransit and delivery_attempts < 2, the system shall transition to DeliveryFailed and set delivery_attempts = delivery_attempts + 1 and emit ScheduleRedelivery(tracking_number).`
  - e.g. `InTransit, tracking_number = "0", delivery_attempts = 0 → DeliveryAttemptFailed → DeliveryFailed (delivery_attempts = 1); emits ScheduleRedelivery("0")`
- **SHP-16** `When DeliveryAttemptFailed() occurs, if status == InTransit and delivery_attempts >= 2, the system shall transition to DeliveryFailed and set delivery_attempts = 3.`
  - e.g. `InTransit, delivery_attempts = 2 → DeliveryAttemptFailed → DeliveryFailed (delivery_attempts = 3); emits nothing`

### Delivered

- **SHP-04** `While in Delivered, Shipment shall have carrier != "" and tracking_number != "".` — *proved for all reachable states*

### DeliveryFailed

- **SHP-17** `While in DeliveryFailed, Shipment shall have carrier != "" and tracking_number != "".` — *proved for all reachable states*
- **SHP-11** `When RetryDelivery() occurs, if status == DeliveryFailed and carrier != "" and tracking_number != "" and delivery_attempts < 3, the system shall transition to InTransit and emit DispatchCarrier(carrier, tracking_number).`
  - e.g. `DeliveryFailed, carrier = "0", tracking_number = "0", delivery_attempts = 1 → RetryDelivery → InTransit; emits DispatchCarrier("0", "0")`
- **SHP-12** `When ReturnToSender() occurs, if status == DeliveryFailed and delivery_attempts == 3, the system shall transition to Returned and emit InitiateCarrierReturn(tracking_number).`
  - e.g. `DeliveryFailed, tracking_number = "0", delivery_attempts = 3 → ReturnToSender → Returned; emits InitiateCarrierReturn("0")`
- **SHP-14** `When RetryDelivery() occurs, if status == DeliveryFailed and delivery_attempts >= 3, the system shall ignore because "no redelivery is scheduled after the third failed attempt".`
- **SHP-15** `When ReturnToSender() occurs, if status == DeliveryFailed and delivery_attempts < 3, the system shall reject with "return to sender only after 3 failed delivery attempts".`

### Returned

- **SHP-06** `While in Returned, a Shipment shall not emit NotifyDelivered.` — *proved for all reachable states*
- **SHP-18** `When RetryDelivery() occurs, if status == Returned, the system shall ignore because "the shipment is already on its way back to the sender".`

## State × event

| State | `GenerateLabel` | `HandOffToCarrier` | `ConfirmDelivery` | `DeliveryAttemptFailed` | `RetryDelivery` | `ReturnToSender` |
| --- | --- | --- | --- | --- | --- | --- |
| PendingLabel (initial) | `SHP-07` → LabelCreated<br>`SHP-13` reject | — | — | — | — | — |
| LabelCreated | — | `SHP-08` → InTransit | — | — | — | — |
| InTransit | — | — | `SHP-09` → Delivered | `SHP-10` → DeliveryFailed<br>`SHP-16` → DeliveryFailed | — | — |
| Delivered (terminal) | — | — | — | — | — | — |
| DeliveryFailed | — | — | — | — | `SHP-11` → InTransit<br>`SHP-14` ignore | `SHP-12` → Returned<br>`SHP-15` reject |
| Returned (terminal) | — | — | — | — | `SHP-18` ignore | — |

→ State: transition · stay: a transition that keeps the state · reject · ignore · —: no rule handles the event in that state

## Lifecycle

```mermaid
stateDiagram-v2
    [*] --> PendingLabel
    PendingLabel --> LabelCreated: GenerateLabel [SHP-07]
    LabelCreated --> InTransit: HandOffToCarrier [SHP-08]
    InTransit --> Delivered: ConfirmDelivery [SHP-09]
    InTransit --> DeliveryFailed: DeliveryAttemptFailed [SHP-10]
    InTransit --> DeliveryFailed: DeliveryAttemptFailed [SHP-16]
    DeliveryFailed --> InTransit: RetryDelivery [SHP-11]
    DeliveryFailed --> Returned: ReturnToSender [SHP-12]
```
