(* The types of expressions, and when two of them mix. *)

open Ast

(* Types of expressions. [State] is the spec's own state; [SubState a] the
   state of the sub-machine imported as [a]; [Ref a] a sub-machine value;
   [Named n] a value of a declared type. [Num] and [Str] are the types of
   literals (and of constants of type Int or String, which name literals):
   they take the type of what they meet, so that [pct <= 50] and
   [id == "x"] type-check whatever the named type of [pct] or [id]. [Any]
   is the type of an expression that already produced an error, so that
   one mistake is reported once. *)
type vty =
  | Int
  | Bool
  | String
  | State
  | SubState of string
  | Ref of string
  | Enum of string
  | Named of named
  | Num
  | Str
  | Set of vty
  | Map of vty * vty
  | Any

let is_named = function
  | Named _ -> true
  | Int | Bool | String | State | SubState _ | Ref _ | Enum _ | Num | Str | Set _ | Map _ | Any ->
      false

let rec vty_of_ty = function
  | TInt -> Int
  | TBool -> Bool
  | TString -> String
  | TState _ -> State
  | TRef a -> Ref a
  | TEnum e -> Enum e
  | TNamed n -> Named n
  | TSet t -> Set (vty_of_ty t)
  | TMap (k, v) -> Map (vty_of_ty k, vty_of_ty v)

let rec string_of_vty = function
  | Int | Num -> "Int"
  | Bool -> "Bool"
  | String | Str -> "String"
  | State -> "State"
  | SubState a -> a ^ "::State"
  | Ref a | Enum a -> a
  | Named n -> n.named_name
  | Set t -> Printf.sprintf "Set<%s>" (string_of_vty t)
  | Map (k, v) -> Printf.sprintf "Map<%s, %s>" (string_of_vty k) (string_of_vty v)
  | Any -> "?"

(* A literal of the base, or a value of a named type with that base *)
let literal_fits base = function
  | Named n -> n.named_base = base
  | Int | Num -> base = TInt
  | String | Str -> base = TString
  | Bool | State | SubState _ | Ref _ | Enum _ | Set _ | Map _ | Any -> false

(* Values of the two types mix (in a comparison, an assignment or an
   argument): the same type, or a literal and a type of its base. A named
   type mixes with nothing else: not with another named type, and not
   with plain values of its base. *)
let rec compatible a b =
  match (a, b) with
  | Any, _ | _, Any -> true
  | Num, t | t, Num -> literal_fits TInt t
  | Str, t | t, Str -> literal_fits TString t
  | Set x, Set y -> compatible x y
  | Map (k1, v1), Map (k2, v2) -> compatible k1 k2 && compatible v1 v2
  | (Int | Bool | String | State | SubState _ | Ref _ | Enum _ | Named _ | Set _ | Map _), _ ->
      a = b

(* The type with every named type replaced by its base *)
let rec erase_vty = function
  | Named n -> vty_of_ty (erase n.named_base)
  | Set t -> Set (erase_vty t)
  | Map (k, v) -> Map (erase_vty k, erase_vty v)
  | (Int | Bool | String | State | SubState _ | Ref _ | Enum _ | Num | Str | Any) as t -> t

(* The values are Ints: plain, literal, or of a named type over Int *)
let is_numeric = function
  | Int | Num | Any -> true
  | Named n -> n.named_base = TInt
  | Bool | String | Str | State | SubState _ | Ref _ | Enum _ | Set _ | Map _ -> false

(* Why two types do not mix, and the fix, for messages *)
let mixing_advice =
  "a value of a named type combines only with values of the same type and with literals: declare \
   both sides with the same type"

(* The type two Int operands of an arithmetic operator or an ordering
   share: a literal takes the other's; [None] when they mix two types *)
let unify_numeric a b =
  match (a, b) with
  | Any, _ | _, Any -> Some Any
  | Num, t | t, Num -> Some t
  | (Int | Bool | String | State | SubState _ | Ref _ | Enum _ | Named _ | Str | Set _ | Map _), _
    ->
      if a = b then Some a else None

(* TYPE-03: unit algebra for *, /, % on LANG-03 nominal types:
   - Cents * Int : Cents, Int * Cents : Cents, Cents * Cents : error
   - Cents / Int : Cents, Cents / Cents : Int, Int / Cents : error
   - Cents % Int : Cents, Cents % Cents : Cents, Int % Cents : error *)
let unify_unit_op op a b =
  match (op, a, b) with
  | _, Any, _ | _, _, Any -> Some Any
  | Mul, Named u, (Int | Num) | Mul, (Int | Num), Named u -> Some (Named u)
  | Mul, Named _, Named _ -> None
  | Div, Named u, (Int | Num) -> Some (Named u)
  | Div, Named u, Named v -> if u = v then Some Int else None
  | Div, (Int | Num), Named _ -> None
  | Mod, Named u, (Int | Num) -> Some (Named u)
  | Mod, Named u, Named v -> if u = v then Some (Named u) else None
  | Mod, (Int | Num), Named _ -> None
  | (Mul | Div | Mod), _, _ -> unify_numeric a b
  | (Add | Sub | Lt | Lte | Gt | Gte | Eq | Neq | And | Or | Implies), _, _ -> unify_numeric a b
