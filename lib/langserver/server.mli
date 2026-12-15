(** The Orthos language server: LSP over stdio for [.orthos] and [.migrate] documents.

    Methods: [initialize], [shutdown], [exit]; [textDocument/didOpen], [didChange] (full sync;
    ranged edits are applied if a client sends them), [didSave], [didClose]; requests
    [textDocument/hover], [definition], [documentSymbol] and [codeLens]; the server publishes
    [textDocument/publishDiagnostics].

    The lint pipeline runs in-process, once the document has been idle for a short debounce (at once
    after open and save). A run cannot be interrupted (single-threaded, and Z3 calls do not yield),
    but its answer is dropped when the document changed while it ran. *)

type t

val create : ?debounce:float -> unit -> t

val serve : ?debounce:float -> Unix.file_descr -> out_channel -> int
(** [serve fd oc] speaks LSP, reading [fd] and writing [oc], until [exit] or the end of the input;
    the result is the process exit status (0 after [shutdown] and [exit], 1 otherwise). [debounce]
    is in seconds. *)

(** {1 The pieces of {!serve}, for tests} *)

val handle_text : t -> now:float -> string -> Yojson.Safe.t list
(** The messages to send in answer to one message's text. [now] is the clock in seconds. *)

val next_due : t -> float option
(** When the next lint run is due. *)

type job

val take_due : t -> now:float -> job option
(** The run that is due at [now], if any; taking it marks it started. *)

val run_job : job -> Analyze.t

val finish : t -> job -> Analyze.t -> Yojson.Safe.t list
(** The messages that publish a finished run, none if the document changed since the run started. *)
