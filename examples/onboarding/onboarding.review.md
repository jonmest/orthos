# Onboarding — review

**25 rules · 10 safety rules proved for all reachable states · 0 errors · 0 warnings · 1 note**

## Findings

No errors or warnings.

<details>
<summary>1 note</summary>

- **note** `missing-timeout` `ONB-15`: waiting state Submitting (entered after emitting SubmitOnboarding) has no timeout handler: add a TimerFired or `timeout` event transition, or mark `waits indefinitely Submitting`

</details>

## Rules

Each transition rule has one example found by the solver: the event with its params, the resulting state and the commands emitted. Its start state is reached from the initial state unless marked "(satisfies invariants)".

### OrgStep

- **ONB-06** `While in OrgStep, a Wizard shall not emit SubmitOnboarding, NavigateToDashboard.` — *proved for all reachable states*
- **ONB-10** `When SetOrgName(name: String) occurs, if status == OrgStep and name != "", the system shall transition to AppStep and set org_name = name.`
  - e.g. `OrgStep, org_name = "" → SetOrgName(name = "0") → AppStep (org_name = "0"); emits nothing`
- **ONB-22** `When SetOrgName(name: String) occurs, if status == OrgStep and name == "", the system shall reject with "the organization name must not be empty".`

### AppStep

- **ONB-01** `While in AppStep, Wizard shall have org_name != "".` — *proved for all reachable states*
- **ONB-07** `While in AppStep, a Wizard shall not emit SubmitOnboarding, NavigateToDashboard.` — *proved for all reachable states*
- **ONB-11** `When SelectApp(app: String) occurs, if status == AppStep and org_name != "" and app != "", the system shall transition to AgreementsStep and set selected_app = app, app_agreements_accepted = false.`
  - e.g. `AppStep, org_name = "0", selected_app = "", app_agreements_accepted = false → SelectApp(app = "0") → AgreementsStep (selected_app = "0"); emits nothing`
- **ONB-19** `When GoBack() occurs, if status == AppStep, the system shall transition to OrgStep.`
  - e.g. `AppStep → GoBack → OrgStep; emits nothing`
- **ONB-23** `When SelectApp(app: String) occurs, if status == AppStep and app == "", the system shall reject with "an app must be selected".`

### AgreementsStep

- **ONB-02** `While in AgreementsStep, Wizard shall have org_name != "" and selected_app != "".` — *proved for all reachable states*
- **ONB-08** `While in AgreementsStep, a Wizard shall not emit SubmitOnboarding, NavigateToDashboard.` — *proved for all reachable states*
- **ONB-12** `When AcceptGeneralAgreement() occurs, if status == AgreementsStep, the system shall stay in AgreementsStep and set general_accepted = true.`
  - e.g. `AgreementsStep, general_accepted = false → AcceptGeneralAgreement → AgreementsStep (general_accepted = true); emits nothing`
- **ONB-13** `When AcceptAppAgreements() occurs, if status == AgreementsStep and selected_app != "", the system shall stay in AgreementsStep and set app_agreements_accepted = true.`
  - e.g. `AgreementsStep, selected_app = "0", app_agreements_accepted = false → AcceptAppAgreements → AgreementsStep (app_agreements_accepted = true); emits nothing`
- **ONB-14** `When ProceedToConfirm() occurs, if status == AgreementsStep and general_accepted and app_agreements_accepted, the system shall transition to ConfirmStep.`
  - e.g. `AgreementsStep, general_accepted = true, app_agreements_accepted = true → ProceedToConfirm → ConfirmStep; emits nothing`
- **ONB-20** `When GoBack() occurs, if status == AgreementsStep, the system shall transition to AppStep.`
  - e.g. `AgreementsStep → GoBack → AppStep; emits nothing`
- **ONB-24** `When ProceedToConfirm() occurs, if status == AgreementsStep and ((not general_accepted) or (not app_agreements_accepted)), the system shall reject with "both agreements must be accepted first".`

### ConfirmStep

- **ONB-03** `While in ConfirmStep, Wizard shall have org_name != "" and selected_app != "" and general_accepted and app_agreements_accepted.` — *proved for all reachable states*
- **ONB-15** `When Confirm() occurs, if status == ConfirmStep and org_name != "" and selected_app != "" and general_accepted and app_agreements_accepted, the system shall transition to Submitting and emit SubmitOnboarding(org_name, selected_app).`
  - e.g. `ConfirmStep, org_name = "0", selected_app = "0", general_accepted = true, app_agreements_accepted = true → Confirm → Submitting; emits SubmitOnboarding("0", "0")`
- **ONB-21** `When GoBack() occurs, if status == ConfirmStep, the system shall transition to AgreementsStep.`
  - e.g. `ConfirmStep → GoBack → AgreementsStep; emits nothing`

### Submitting

- **ONB-04** `While in Submitting, Wizard shall have org_name != "" and selected_app != "" and general_accepted and app_agreements_accepted.` — *proved for all reachable states*
- **ONB-16** `When BackendSucceeded() occurs, if status == Submitting, the system shall transition to Completed and emit PersistOnboarding(org_name, selected_app), NavigateToDashboard.`
  - e.g. `Submitting, org_name = "0", selected_app = "0" → BackendSucceeded → Completed; emits PersistOnboarding("0", "0"), NavigateToDashboard`
- **ONB-17** `When BackendFailed(error_code: Int) occurs, if status == Submitting, the system shall transition to Failed and emit ShowError(error_code).`
  - e.g. `Submitting → BackendFailed(error_code = 0) → Failed; emits ShowError(0)`

### Completed

- **ONB-05** `While in Completed, Wizard shall have org_name != "" and selected_app != "" and general_accepted and app_agreements_accepted.` — *proved for all reachable states*

### Failed

- **ONB-05B** `While in Failed, Wizard shall have org_name != "" and selected_app != "" and general_accepted and app_agreements_accepted.` — *proved for all reachable states*
- **ONB-09** `While in Failed, a Wizard shall not emit NavigateToDashboard.` — *proved for all reachable states*
- **ONB-18** `When Retry() occurs, if status == Failed, the system shall transition to ConfirmStep and emit ClearError.`
  - e.g. `Failed → Retry → ConfirmStep; emits ClearError`

## State × event

| State | `SetOrgName` | `SelectApp` | `AcceptGeneralAgreement` | `AcceptAppAgreements` | `ProceedToConfirm` | `Confirm` |
| --- | --- | --- | --- | --- | --- | --- |
| OrgStep (initial) | `ONB-10` → AppStep<br>`ONB-22` reject | — | — | — | — | — |
| AppStep | — | `ONB-11` → AgreementsStep<br>`ONB-23` reject | — | — | — | — |
| AgreementsStep | — | — | `ONB-12` stay | `ONB-13` stay | `ONB-14` → ConfirmStep<br>`ONB-24` reject | — |
| ConfirmStep | — | — | — | — | — | `ONB-15` → Submitting |
| Submitting | — | — | — | — | — | — |
| Completed (terminal) | — | — | — | — | — | — |
| Failed | — | — | — | — | — | — |

| State | `BackendSucceeded` | `BackendFailed` | `Retry` | `GoBack` |
| --- | --- | --- | --- | --- |
| OrgStep (initial) | — | — | — | — |
| AppStep | — | — | — | `ONB-19` → OrgStep |
| AgreementsStep | — | — | — | `ONB-20` → AppStep |
| ConfirmStep | — | — | — | `ONB-21` → AgreementsStep |
| Submitting | `ONB-16` → Completed | `ONB-17` → Failed | — | — |
| Completed (terminal) | — | — | — | — |
| Failed | — | — | `ONB-18` → ConfirmStep | — |

→ State: transition · stay: a transition that keeps the state · reject · ignore · —: no rule handles the event in that state

## Lifecycle

```mermaid
stateDiagram-v2
    [*] --> OrgStep
    OrgStep --> AppStep: SetOrgName [ONB-10]
    AppStep --> AgreementsStep: SelectApp [ONB-11]
    AgreementsStep --> AgreementsStep: AcceptGeneralAgreement [ONB-12]
    AgreementsStep --> AgreementsStep: AcceptAppAgreements [ONB-13]
    AgreementsStep --> ConfirmStep: ProceedToConfirm [ONB-14]
    ConfirmStep --> Submitting: Confirm [ONB-15]
    Submitting --> Completed: BackendSucceeded [ONB-16]
    Submitting --> Failed: BackendFailed [ONB-17]
    Failed --> ConfirmStep: Retry [ONB-18]
    AppStep --> OrgStep: GoBack [ONB-19]
    AgreementsStep --> AppStep: GoBack [ONB-20]
    ConfirmStep --> AgreementsStep: GoBack [ONB-21]
```
