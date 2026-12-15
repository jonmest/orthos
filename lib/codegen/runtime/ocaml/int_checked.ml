(* Spec Int is unbounded; native int is 63-bit. Overflow raises rather than wrapping. *)
exception Int_overflow of string

let[@warning "-32"] ( +! ) a b =
  let r = a + b in
  if (a >= 0) = (b >= 0) && (r >= 0) <> (a >= 0) then
    raise (Int_overflow "orthos: Int overflow in addition")
  else r

let[@warning "-32"] ( -! ) a b =
  let r = a - b in
  if (a >= 0) <> (b >= 0) && (r >= 0) <> (a >= 0) then
    raise (Int_overflow "orthos: Int overflow in subtraction")
  else r

let[@warning "-32"] ( *! ) a b =
  let r = a * b in
  if a <> 0 && (r / a <> b || (a = -1 && b = min_int)) then
    raise (Int_overflow "orthos: Int overflow in multiplication")
  else r

let[@warning "-32"] ( /! ) a b =
  if b = 0 then raise (Int_overflow "orthos: division by zero")
  else
    let q = a / b and rem = a mod b in
    if rem < 0 then (if b > 0 then q - 1 else q + 1) else q

let[@warning "-32"] ( %! ) a b =
  if b = 0 then raise (Int_overflow "orthos: modulo by zero")
  else
    let rem = a mod b in
    if rem < 0 then rem + abs b else rem
