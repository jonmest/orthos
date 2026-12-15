(** Frozen versions of a spec ([orthos version freeze]): committed copies that migration files name
    as the version they migrate from, so that deployment history does not depend on git history.

    The snapshot of version [N] of [dir/name.orthos] is [dir/versions/name@N.orthos]: the spec's
    text, verbatim, under a header comment that records its domain, version and hash
    ({!Spec_hash.hash}). Sub-machine import paths are rewritten to point from [versions/] to the
    same files. Definitions files are frozen with the snapshot: each is copied into [versions/]
    under a name derived from its content ({!definitions_copy}), and the snapshot imports the copy,
    so a later change to a shared definitions file does not change a frozen version. *)

val path : spec_file:string -> Ast.spec -> string
(** [versions/name@N.orthos] next to the spec file. *)

val definitions_copy : import_path:string -> source:string -> string
(** [name@<content digest>.orthos]: the file name, in [versions/], of the frozen copy of the
    definitions file [import_path] whose text is [source]. *)

val render :
  source:string -> Ast.spec -> hash:string -> frozen_uses:(string * string) list -> string
(** The snapshot's text: the header, then [source] (the spec's text) with its import paths
    rewritten. [frozen_uses] maps the import path of each definitions file to its frozen copy's name
    ({!definitions_copy}). *)

val recorded_hash : string -> string option
(** The hash a snapshot's header records, if it has the header. *)

val verify : source:string -> hash:string -> Finding.finding list
(** Errors ([migration-version-mismatch]) when [source], parsed as [spec] whose hash is [hash], is
    not an intact snapshot: it has no header, or its text no longer has the recorded hash. *)
