open Ears.Ast
open Model.Ir
open Rust_syntax
open Rust_payload

let names_impl name values =
  let name_arms = List.map (fun v -> Layout.linef "%s::%s => %s," name v (string_lit v)) values in
  let from_arms =
    List.map (fun v -> Layout.linef "%s => Some(%s::%s)," (string_lit v) name v) values
  in
  Layout.concat
    [
      docs [ "The name of the value, as persisted." ];
      braces "pub fn name(self) -> &'static str {" (braces "match self {" (Layout.concat name_arms));
      Layout.blank;
      docs [ "The value with this name." ];
      braces "pub fn from_name(name: &str) -> Option<Self> {"
        (braces "match name {" (Layout.concat (from_arms @ [ Layout.line "_ => None," ])));
    ]

let status_enum_decl name states =
  Layout.concat
    [
      Layout.line "#[derive(Debug, Clone, Copy, PartialEq, Eq)]";
      braces
        (Printf.sprintf "pub enum %s {" name)
        (Layout.concat (List.map (fun s -> Layout.linef "%s," s) states));
      Layout.blank;
      braces (Printf.sprintf "impl %s {" name) (names_impl name states);
      Layout.blank;
    ]

let enum_decl (e : enum_decl) =
  let name = e.enum_name and n = List.length e.enum_values in
  let map = total_map name in
  let all = String.concat ", " (List.map (fun v -> name ^ "::" ^ v) e.enum_values) in
  Layout.concat
    [
      Layout.line "#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]";
      braces
        (Printf.sprintf "pub enum %s {" name)
        (Layout.concat (List.map (fun v -> Layout.linef "%s," v) e.enum_values));
      Layout.blank;
      braces (Printf.sprintf "impl %s {" name)
        (Layout.concat
           [
             docs [ "Every value, in declaration order." ];
             Layout.linef "pub const ALL: [%s; %d] = [%s];" name n all;
             Layout.blank;
             names_impl name e.enum_values;
           ]);
      Layout.blank;
      docs [ Printf.sprintf "A value for every `%s`." name ];
      textf
        {|#[derive(Debug, Clone, PartialEq, Eq)]
pub struct %s<V>(pub [V; %d]);

impl<V> std::ops::Index<%s> for %s<V> {
    type Output = V;
    fn index(&self, key: %s) -> &V {
        &self.0[key as usize]
    }
}

impl<V: Clone> %s<V> {
    /// The map with `key` set to `value`.
    pub fn put(&self, key: %s, value: V) -> Self {
        let mut map = self.clone();
        map.0[key as usize] = value;
        map
    }

    /// The map holding `f(key)` at every key.
    pub fn from_fn(f: impl Fn(%s) -> V) -> Self {
        %s(%s::ALL.map(f))
    }
}
|}
        map n name map name map name name map name;
      Layout.blank;
    ]

let string_named_type name =
  textf
    {|#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct %s(String);

impl %s {
    /// The value as a String.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl From<String> for %s {
    fn from(value: String) -> Self {
        %s(value)
    }
}

impl From<&str> for %s {
    fn from(value: &str) -> Self {
        %s(value.to_string())
    }
}
|}
    name name name name name name

let int_named_type (n : named) =
  let name = n.named_name in
  let conversion =
    match
      Named.in_range
        ~lo_le:(fun l -> Printf.sprintf "%d <= value" l)
        ~le_hi:(fun h -> Printf.sprintf "value <= %d" h)
        n
    with
    | Some test ->
        textf
          {|impl TryFrom<i64> for %s {
    /// What the value should have been: %s.
    type Error = &'static str;

    fn try_from(value: i64) -> Result<Self, Self::Error> {
        if %s {
            Ok(%s(value))
        } else {
            Err(%s)
        }
    }
}
|}
          name (describe_named n) test name
          (string_lit (describe_named n))
    | None ->
        textf
          {|impl From<i64> for %s {
    fn from(value: i64) -> Self {
        %s(value)
    }
}
|}
          name name
  in
  Layout.concat
    [
      textf
        {|#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct %s(i64);

impl %s {
    /// The value as an Int.
    pub fn get(self) -> i64 {
        self.0
    }
}

|}
        name name;
      conversion;
    ]

(* A named type is a newtype whose field is private: only its [TryFrom]
   (a range type, which checks the range) or [From] (a type without one)
   makes a value, so no other value of the base (and no value of another
   named type) passes for it. [get] or [as_str] reads the base back. *)
let named_type_decl (d : type_decl) =
  let n = d.type_named in
  Layout.concat
    [
      docs [ Printf.sprintf "`%s`." (string_of_named n) ];
      (match erase n.named_base with
      | TString -> string_named_type n.named_name
      | TInt | TBool | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _ | TMap _ -> int_named_type n);
      Layout.blank;
    ]

(* The payload enum: the status with the fields that exist only in it *)
let payload_enum_decl (model : model) =
  let name = payload_enum model in
  let variant st =
    match payload_of model st with
    | [] -> Layout.linef "%s," st
    | fs ->
        Layout.linef "%s { %s }," st
          (String.concat ", " (List.map (fun (f, ty) -> f ^ ": " ^ rust_ty ty) fs))
  in
  let status_arm st =
    Layout.linef "%s::%s%s => Status::%s," name st
      (if payload_of model st = [] then "" else " { .. }")
      st
  in
  Layout.concat
    [
      docs [ "The status, with the fields that exist only in it." ];
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces (Printf.sprintf "pub enum %s {" name) (Layout.concat (List.map variant model.states));
      Layout.blank;
      braces (Printf.sprintf "impl %s {" name)
        (Layout.concat
           [
             docs [ "The status this payload belongs to." ];
             braces "pub fn status(&self) -> Status {"
               (braces "match self {" (Layout.concat (List.map status_arm model.states)));
           ]);
      Layout.blank;
    ]

(* The enums every spec declares: states, sub-machine statuses and enum types *)
let enums (model : model) =
  Layout.concat
    (status_enum_decl "Status" model.states
     :: List.map
          (fun (sub : sub_machine) ->
            Layout.concat
              [
                docs
                  [
                    Printf.sprintf "The status of the %s sub-machine: its value in this core."
                      sub.sub_alias;
                  ];
                status_enum_decl (status_enum sub.sub_alias) sub.sub_states;
              ])
          model.sub_machines
    @ List.map enum_decl model.enums)

(* The state struct is opaque (GEN-02): its fields are private, read through getters *)
let getter (fname, fty) =
  let ret_ty, body =
    match fty with
    | TInt | TBool | TState _ | TRef _ | TEnum _ -> (rust_ty fty, "self." ^ fname)
    | TNamed _ when Rust_expr.is_owned fty -> ("&" ^ rust_ty fty, "&self." ^ fname)
    | TNamed _ -> (rust_ty fty, "self." ^ fname)
    | TString -> ("&str", "&self." ^ fname)
    | TSet t -> (Printf.sprintf "&[%s]" (rust_ty t), "&self." ^ fname)
    | TMap _ -> ("&" ^ rust_ty fty, "&self." ^ fname)
  in
  braces (Printf.sprintf "pub fn %s(&self) -> %s {" fname ret_ty) (Layout.line body)

let state_struct (model : model) =
  let name = model.domain ^ "State" in
  let fields =
    if has_payloads model then entity_fields model
    else List.filter (fun (f, _) -> f <> model.state_field) model.fields
  in
  let status_getters =
    if has_payloads model then
      [
        docs [ "The current status." ];
        braces "pub fn status(&self) -> Status {" (Layout.line "self.payload.status()");
        Layout.blank;
        docs [ "The current status with the fields that exist only in it." ];
        braces
          (Printf.sprintf "pub fn payload(&self) -> &%s {" (payload_enum model))
          (Layout.line "&self.payload");
      ]
    else
      [
        docs [ "The current status." ];
        braces "pub fn status(&self) -> Status {" (Layout.line "self.status");
      ]
  in
  Layout.concat
    [
      Layout.when_ (has_payloads model) (fun () -> payload_enum_decl model);
      Layout.line "#[derive(Debug, Clone, PartialEq, Eq)]";
      braces
        (Printf.sprintf "pub struct %s {" name)
        (Layout.concat
           ((if has_payloads model then [ Layout.linef "payload: %s," (payload_enum model) ]
             else [ Layout.line "status: Status," ])
           @ List.map (fun (f, ty) -> Layout.linef "%s: %s," f (rust_ty ty)) fields));
      Layout.blank;
      braces (Printf.sprintf "impl %s {" name)
        (Layout.concat
           (status_getters @ List.concat_map (fun f -> [ Layout.blank; getter f ]) fields));
      Layout.blank;
    ]

let layout (model : model) =
  Layout.concat
    [ enums model; Layout.concat (List.map named_type_decl model.types); state_struct model ]
