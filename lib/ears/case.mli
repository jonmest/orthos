(** Case conversions between the spellings of one name, shared by the code generators and by the
    validators that read generated code back. *)

val snake_case : string -> string
(** [OrderPlaced] is [order_placed], [HTTPServer] is [http_server]; already-snake names are
    unchanged. *)

val lower_camel : string -> string
(** [order_placed] is [orderPlaced]. *)

val upper_camel : string -> string
(** [order_placed] is [OrderPlaced]. *)
