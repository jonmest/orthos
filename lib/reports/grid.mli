(** The state x event table of a spec: for each declared state (rows) and declared event (columns),
    the rules that handle the event there. *)

(** What a rule does with its event in a state. *)
type handling =
  | Moves_to of string  (** a transition to another state *)
  | Stays  (** a transition that keeps the state *)
  | Rejects
  | Ignores

val handlers : Ears.Ast.spec -> state:string -> event:string -> (string * handling) list
(** The rules that handle the event in the state, in rule order. A rule whose guard names no state
    handles the event in every state. *)

val markdown : ?gaps:(string * string) list -> ?unreachable:string list -> Ears.Ast.spec -> string
(** Markdown tables with a legend. A cell lists its rules in rule order (["R-01 → Next"],
    ["R-02 stay"], ["R-03 reject"], ["R-04 ignore"]), or ["—"] when no rule handles the event in
    that state. Rows are marked initial, terminal or not reached; with many events the columns are
    split over several tables.

    [gaps] are the (state, event) cells where some inputs fall through the guards of the rules that
    handle them, marked ⚠. [unreachable] are the states no path reaches. *)
