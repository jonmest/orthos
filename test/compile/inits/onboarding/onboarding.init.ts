// Field values for the initial state of examples/onboarding/onboarding.orthos.
// test/compile/run.sh passes them to the generated `create`, which checks
// them against the spec, and runs the property tests and the simulator from
// the state it returns.
import type { OnboardingInit } from "./onboarding.ts";

export const init: OnboardingInit = {
  org_name: "",
  selected_app: "",
  general_accepted: false,
  app_agreements_accepted: false,
};
