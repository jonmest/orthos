(** The runtime of the generated parsers ([parseEvent], [restore]): field validators embedded from
    [runtime/ts/]. *)

type helper

val helpers :
  uses:Ts_uses.use list ->
  persist_uses:Ts_uses.use list ->
  ev_uses:Ts_uses.use list ->
  has_named:bool ->
  helper list
(** The helpers a core needs, in emission order. [uses] is what everything parsed needs,
    [persist_uses] what [restore] reads, [ev_uses] what [parseEvent] reads. *)

val runtime : mode:Ts_syntax.mode -> helper list -> Layout.t
